#' Resolve bibliographic author homonyms
#'
#' Resolve author-name variants from parsed name evidence. Each distinct
#' surname core is handled independently, and only name forms supported by
#' compatible given-name evidence are grouped.
#'
#' @param x A data frame with one row per author occurrence.
#' @param name_col Name of the column containing the original author names.
#' @param year_col Optional date or year column used to select the
#'   representative name. The most recent non-missing value is preferred.
#'   If `NULL`, the first occurrence is preferred. 
#' @param assign_ambiguous_to_largest If `TRUE`, assign ambiguous forms to
#'   their uniquely largest compatible group. Otherwise, leave them
#'   unassigned.
#' @param one_letter_particle_prefix If `TRUE`, allow a single-letter
#'   apostrophe particle to provide an additional surname comparison key.
#' @param proof_of_identity_cols Optional character vector of column names
#'   containing identity evidence. Groups sharing an identical non-missing
#'   value within one of these columns are merged in a second pass.
#'   Values are compared exactly. If `NULL` or empty, no second pass
#'   is performed.
#' @param progress Print short progress messages.
#'
#' @return The input data frame with five additional columns:
#'   `clean_name`, `author_name_group`, `author_id`,
#'   `author_name_order_candidate`, and `author_name_resolved`.
#'   `author_name_group` records the name-based groups, while `author_id`
#'   records the final groups after optional identity-based merging.
#'
#' @details
#' Forms are first deduplicated using their parsed comparison evidence and
#' grouped by `last_core_norm`. A surname block containing a single distinct
#' form is assigned immediately. Forms without complete given names or
#' initials are handled separately using suffix compatibility; they are not
#' sent through the given-name resolver.
#'
#' **Comparison permutations**
#'
#' | Form A | Form B | Permutation before comparison |
#' |:--|:--|:--|
#' | Complete compound name | Complete non-compound name | Reduce the compound in A to its first component; never reduce both sides. |
#' | Complete non-compound name | Complete compound name | Reduce the compound in B to its first component; never reduce both sides. |
#' | Complete name | Explicit initials | Compare A's derived initials unchanged with B's explicit initials after applicable particle and compound-component initials are removed. |
#' | Explicit initials | Complete name | Apply the same rule in the opposite direction. |
#' | Explicit initials | Explicit initials | Remove particle initials explained by the other forms and optional compound-component initials on both explicit vectors. |
#'
#' The three passes run cumulatively: complete names, complete-name-derived
#' initials against explicit initials, then explicit initials against explicit
#' initials. Each pass returns compatible, incompatible, or no evidence. Any
#' incompatibility rejects the pair immediately; at least one positive
#' comparison is required. Particle and compound reductions apply only to
#' explicit initials. Derived initials are always calculated from the primary
#' given-name tokens and are never reduced. Thus `J-F` is expanded to `J F`
#' and can support `Jean-François`, while the derived initials of
#' `Jean-François` remain `J`.
#'
#' Groups are strict: every pair of informative forms in a group must be
#' compatible. A form compatible with multiple groups is a bridge and is
#' kept ambiguous rather than merging those groups.
#'
#' Forms compatible with exactly one group are assigned automatically.
#' Ambiguous forms remain unassigned when
#' `assign_ambiguous_to_largest = FALSE`. When `TRUE`, they are assigned
#' to the largest compatible group, provided that it is uniquely largest.
#' 
#' Simple two-token given-name/surname inversions are flagged in
#' `author_name_order_candidate`; they are never merged automatically.
#'
#' @examples
#' authors <- data.frame(
#'   author_name = c("John Frank Smith", "Frank Smith", "J. F. Smith"),
#'   date = c(2020, 2021, 2022)
#' )
#' resolve_homonyms(authors, year_col = "date")
#'
#' @export
resolve_homonyms <- function(
  x,
  name_col = "author_name",
  year_col = NULL,
  assign_ambiguous_to_largest = TRUE,
  one_letter_particle_prefix = TRUE,
  proof_of_identity_cols = NULL,
  progress = FALSE
) {
  if (!is.data.frame(x) || anyDuplicated(names(x))) {
    stop("`x` must be a data frame with unique column names.", call. = FALSE)
  }
  .check_cols(x, name_col, "name_col", one = TRUE)
  if (!is.null(year_col)) .check_cols(x, year_col, "year_col", one = TRUE)
  if (!is.null(proof_of_identity_cols)) {
    .check_cols(x, proof_of_identity_cols, "proof_of_identity_cols")
  }
  flags <- list(assign_ambiguous_to_largest, one_letter_particle_prefix, progress)
  if (!all(vapply(flags, function(f) isTRUE(f) || isFALSE(f), logical(1)))) {
    stop("Logical arguments must be TRUE or FALSE.", call. = FALSE)
  }
  collisions <- intersect(c("clean_name", "author_name_group", "author_id",
    "author_name_order_candidate", "author_name_resolved"), names(x))
  if (length(collisions)) {
    stop("Output columns already exist in `x`: ",
         paste(collisions, collapse = ", "), call. = FALSE)
  }

  names_x <- as.character(x[[name_col]])
  if (!length(names_x)) {
    x$clean_name <- x$author_name_resolved <- character()
    x$author_name_group <- x$author_id <- integer()
    x$author_name_order_candidate <- logical()
    return(x)
  }

  # Everything below works on distinct names, then on distinct forms.
  if (progress) cat("Parsing and deduplicating name forms...\n")
  ux <- unique(names_x)
  row_name <- match(names_x, ux)

  parsed <- parse_names(ux)
  clean <- parsed$original
  clean[!nzchar(clean)] <- NA_character_
  x$clean_name <- clean[row_name]

  if (progress) cat("Preprocess name forms...\n")
  forms <- .prepare_forms_resolve(parsed)
  
  row_form <- forms$id[row_name]
  x$author_name_order_candidate <- .order_candidates_resolve(forms)[row_form]
  frequency <- tabulate(row_form, length(forms$key))

  surname <- .surname_keys_resolve(forms, one_letter_particle_prefix)
  
  ord <- order(surname, na.last = NA, method = "radix")

if (length(ord)) {
  ends <- c(
    which(surname[ord[-1L]] != surname[ord[-length(ord)]]),
    length(ord)
  )

  starts <- c(1L, head(ends, -1L) + 1L)
} else {
  starts <- ends <- integer()
}

n_blocks <- length(ends)
  
 step <- max(1L, n_blocks %/% 100L)

  form_group <- rep(NA_integer_, length(surname))
  n_groups <- 0L
  cluster_forms <- forms[names(forms) != "id"]

for (b in seq_len(n_blocks)) {
  ids <- ord[starts[b]:ends[b]]
  local <- if (length(ids) == 1L) 1L else .cluster_block_resolve(
    lapply(cluster_forms, `[`, ids),
    frequency[ids], assign_ambiguous_to_largest)
  
    form_group[ids] <- n_groups + local
    n_local <- if (length(ids) == 1L) 1L else attr(local, "n_clusters")

    form_group[ids] <- n_groups + local
    n_groups <- n_groups + n_local

    if (progress && (b %% step == 0L || b == n_blocks)) {
      cat("\rResolving surname blocks: ", (100L * b) %/% n_blocks, "%", sep = "")
      utils::flush.console()
    }
}
  if (progress) cat("\n")

  # Unresolved occurrences become singleton groups.
  group <- form_group[row_form]
  unresolved <- which(is.na(group))
  group[unresolved] <- n_groups + seq_along(unresolved)
  x$author_name_group <- as.integer(group)
  x$author_id <- x$author_name_group

  # Optional second pass on identity evidence (updates `author_id` only).
  x <- merge_group_by_ids(x, "author_id", proof_of_identity_cols)

  # Representative: most recent valid clean name of each name group.
  rows <- if (is.null(year_col)) seq_along(group) else
    order(-.date_value_resolve(x[[year_col]]), method = "radix")
  rows <- rows[!is.na(x$clean_name[rows])]
  x$author_name_resolved <- x$clean_name[rows][match(group, group[rows])]

  if (progress) {
    cat("Name resolution complete: ", max(group), " groups.\n", sep = "")
  }
  x
}


# Flag simple "John Wang" / "Wang John" inversions; they are never merged.
.order_candidates_resolve <- function(f) {
  ok <- f$single & lengths(f$full) == 1L & lengths(f$derived) == 1L &
    !lengths(f$explicit) & !lengths(f$particles) & is.na(f$suffix) &
    !is.na(f$last_core) & !grepl("[[:space:]]", f$last_core)

  ids <- which(ok)
  out <- logical(length(ok))

  if (length(ids) < 2L) return(out)

  first <- vapply(f$full[ids], `[`, "", 1L)
  key <- paste(first, f$last_core[ids], sep = "\034")
  reverse <- paste(f$last_core[ids], first, sep = "\034")

  out[ids] <- reverse %in% key &
    (reverse != key | key %in% key[duplicated(key)])

  out
}


# Surname blocking key; "O'Hara" also absorbs "Ohara" when unambiguous.
.surname_keys_resolve <- function(f, use_prefix) {
  keys <- f$last_core
  ids <- which(grepl("^[[:alpha:]]'$", f$particle) & !is.na(keys))
  if (!use_prefix || !length(ids)) return(keys)

  alias <- paste0(tolower(substr(f$particle[ids], 1L, 1L)), keys[ids])
  pairs <- unique(cbind(alias, target = keys[ids]))
  ambiguous <- pairs[duplicated(pairs[, 1L]), 1L]
  pairs <- pairs[!pairs[, 1L] %in% ambiguous, , drop = FALSE]

  # Follow alias chains; each step shortens the key, so this terminates.
  repeat {
    pos <- match(keys, pairs[, 1L], incomparables = NA)
    if (all(is.na(pos))) return(keys)
    keys[!is.na(pos)] <- pairs[pos[!is.na(pos)], 2L]
  }
}


# Sortable numeric value of a date or year column (NA when unreadable).
.date_value_resolve <- function(x) {
  if (inherits(x, c("Date", "POSIXt"))) return(as.numeric(as.Date(x)))
  z <- as.character(x)
  out <- suppressWarnings(as.numeric(z))
  todo <- is.na(out) & !is.na(z) & nzchar(trimws(z))
  if (any(todo)) {
    out[todo] <- tryCatch(as.numeric(as.Date(z[todo])),
                          error = function(e) NA_real_)
  }
  out
}
