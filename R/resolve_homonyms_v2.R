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
  is_col <- function(col) is.character(col) && length(col) == 1L &&
    col %in% setdiff(names(x), c("", NA))
  if (!is_col(name_col)) {
    stop("`name_col` must identify one column in `x`.", call. = FALSE)
  }
  if (!is.null(year_col) && !is_col(year_col)) {
    stop("`year_col` must be NULL or identify one column in `x`.", call. = FALSE)
  }
  flags <- list(assign_ambiguous_to_largest, one_letter_particle_prefix, progress)
  if (!all(vapply(flags, function(f) isTRUE(f) || isFALSE(f), logical(1)))) {
    stop("Logical arguments must be TRUE or FALSE.", call. = FALSE)
  }
  collisions <- intersect(c("clean_name", "author_name_group",
    "author_name_order_candidate", "author_name_resolved"), names(x))
  if (length(collisions)) {
    stop("Output columns already exist in `x`: ",
         paste(collisions, collapse = ", "), call. = FALSE)
  }
# proof of id optional cols :
  if (!is.null(proof_of_identity_cols)) {
  if (!is.character(proof_of_identity_cols) ||
      anyNA(proof_of_identity_cols) ||
      any(!nzchar(proof_of_identity_cols)) ||
      anyDuplicated(proof_of_identity_cols) ||
      any(!proof_of_identity_cols %in% names(x))) {
    stop(
      "`proof_of_identity_cols` must contain unique column names ",
      "present in `x`.",
      call. = FALSE
    )
  }
}

  names_x <- as.character(x[[name_col]])
  if (!length(names_x)) {
    x$clean_name <- character()
    x$author_name_group <- integer()
    x$author_name_order_candidate <- logical()
    x$author_name_resolved <- character()
    x$author_id <- integer()
    return(x)
  }

  # Everything below works on distinct names, then on distinct forms.
  if (progress) cat("Parsing and deduplicating name forms...\n")
  ux <- unique(names_x)
  row_name <- match(names_x, ux)
  clean <- clean_names(ux)
  clean[!nzchar(clean)] <- NA_character_
  x$clean_name <- clean[row_name]

  forms <- .prepare_forms_resolve(parse_names(ux))
  row_form <- forms$id[row_name]
  x$author_name_order_candidate <- .order_candidates_resolve(forms)[row_form]
  frequency <- tabulate(row_form, length(forms$key))

  if (progress) cat("Resolving surname blocks...\n")
  surname <- .surname_keys_resolve(forms, one_letter_particle_prefix)
  blocks <- split(seq_along(surname),
    factor(surname, levels = sort(unique(surname), method = "radix")))

  form_group <- rep(NA_integer_, length(surname))
  n_groups <- 0L

  # progres indicator by block:
  n_blocks <- length(blocks)

if (progress) {
  cat("Resolving surname blocks: 0%", appendLF = FALSE)
  flush.console()
}

update_every <- max(1L, ceiling(n_blocks / 100L))
last_pct <- 0L

for (i in seq_along(blocks)) {
  ids <- blocks[[i]]

  local <- if (length(ids) == 1L) 1L else .cluster_block_resolve(
    lapply(forms[names(forms) != "id"], `[`, ids),
    frequency[ids], assign_ambiguous_to_largest
  )

  form_group[ids] <- n_groups + local
  n_groups <- n_groups + max(0L, local, attr(local, "n_clusters"), na.rm = TRUE)

  if (progress && (i %% update_every == 0L || i == n_blocks)) {
    pct <- as.integer(100 * i / n_blocks)

    if (pct > last_pct) {
      cat("\rResolving surname blocks: ", pct, "%", sep = "")
      flush.console()
      last_pct <- pct
    }
  }
}

if (progress) cat("\n")

  # Unresolved occurrences become singleton groups.
  group <- form_group[row_form]
  unresolved <- which(is.na(group))
  group[unresolved] <- n_groups + seq_along(unresolved)
  x$author_name_group <- as.integer(group)
  x$author_id <- x$author_name_group
  # redundant assignment here by default
  # but there is an optionnal 2nd pass :
if (!is.null(proof_of_identity_cols) &&
    length(proof_of_identity_cols)) {
  x <- merge_group_by_ids( x,
    author_id_col = "author_id",
    proof_of_identity_cols = proof_of_identity_cols)
}
  # Representative: most recent valid clean name of each group.
  rows <- if (is.null(year_col)) seq_along(group) else
    order(-.date_value_resolve(x[[year_col]]), method = "radix")
  rows <- rows[!is.na(x$clean_name[rows])]
  x$author_name_resolved <- x$clean_name[rows][match(group, group[rows])]

  if (progress) {
    cat("Name resolution complete: ", max(group), " groups.\n", sep = "")
  }
  x
}


# Length-prefixed key of a token vector, used for deduplication and ordering.
.key_resolve <- function(x) {
  if (!length(x)) return("0")
  paste0(length(x), ":", paste(x, collapse = "\035"))
}


# Build the distinct parsed forms, sorted by decreasing informativeness.
# Because of this order, no further sorting is needed during clustering.
.prepare_forms_resolve <- function(parsed) {
  blank_to_na <- function(z) {
    z <- as.character(z)
    z[!nzchar(z)] <- NA_character_
    z
  }
  split_tokens <- function(z) {
    lapply(strsplit(trimws(z), "[[:space:]]+"), function(t) t[!is.na(t)])
  }
  # Normalize each distinct token once, then rebuild the nested groups.
  normalize_groups <- function(x) {
    raw <- unique(unlist(x, use.names = FALSE))
    norm <- if (length(raw)) split_tokens(.normalize_name(raw)) else list()
    lapply(x, function(groups) Filter(length, lapply(groups, function(g) {
      unlist(norm[match(unlist(g), raw)], use.names = FALSE)
    })))
  }
  flatten <- function(x) lapply(x, function(g) as.character(unlist(g)))
  group_keys <- function(g) vapply(g, .key_resolve, character(1))
  nested_keys <- function(x) vapply(x, function(g) {
    if (length(g)) paste(group_keys(g), collapse = "\034") else "0"
  }, character(1))
  initial <- function(x) substr(x, 1L, 1L)

  full <- normalize_groups(parsed$first_names_components)
  compound <- parsed$compound_names_norm

  f <- list(
    last_core = blank_to_na(parsed$last_core_norm),
    suffix = blank_to_na(tolower(parsed$suffix)),
    particle = blank_to_na(parsed$particle),
    particle_norm = blank_to_na(parsed$particle_norm),
    full = flatten(full),
    # Full names with each compound reduced to its first component.
    reduced = flatten(Map(function(g, comp) {
      hit <- make.unique(group_keys(g)) %in% make.unique(group_keys(comp))
      g[hit] <- lapply(g[hit], `[`, 1L)
      g
    }, full, compound)),
    compound = lengths(compound) > 0L,
    # Optional initial pairs (head, tail) of compound names.
    head = flatten(lapply(compound, lapply, function(g) {
      rep(initial(g[1L]), length(g) - 1L)
    })),
    tail = flatten(lapply(compound, lapply, function(g) initial(g[-1L]))),
    derived = split_tokens(parsed$first_initials_derived_norm),
    explicit = split_tokens(parsed$first_initials_explicit_norm),
    particles = split_tokens(parsed$particle_initials_norm),
    single = lengths(full) == 1L
  )
  n_tokens <- lengths(f$full) + lengths(f$derived) + lengths(f$explicit)
  f$informative <- n_tokens > 0L

  scalar <- function(z) ifelse(is.na(z), "<NA>", paste0(nchar(z), ":", z))
  head_key <- paste(scalar(f$last_core), scalar(f$suffix), sep = "\036")
  detail <- paste(
    scalar(f$particle_norm), scalar(f$particle),
    nested_keys(full), nested_keys(compound),
    group_keys(f$derived), group_keys(f$explicit), group_keys(f$particles),
    sep = "\036"
  )
  f$key <- paste(head_key,
    ifelse(f$informative, detail, "surname_only"), sep = "\036")

  first <- which(!duplicated(f$key))
  first <- first[order(-n_tokens[first], !lengths(f$full)[first],
                       f$key[first], method = "radix")]
  id <- match(f$key, f$key[first])
  c(list(id = id), lapply(f, `[`, first))
}


# Flag simple "John Wang" / "Wang John" inversions; they are never merged.
.order_candidates_resolve <- function(f) {
  ok <- f$single & lengths(f$full) == 1L & lengths(f$derived) == 1L &
    !lengths(f$explicit) & !lengths(f$particles) & is.na(f$suffix) &
    !is.na(f$last_core) & !grepl("[[:space:]]", f$last_core)
  first <- vapply(f$full, `[`, "", 1L)
  key <- paste(first, f$last_core, sep = "\034")
  reverse <- paste(f$last_core, first, sep = "\034")
  known <- key[ok]
  ok & reverse %in% known &
    (reverse != key | key %in% known[duplicated(known)])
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


# One row per form, one column per token, values = number of occurrences.
.count_matrix_resolve <- function(x, vocabulary) {
  n <- length(x)
  cell <- rep(seq_len(n), lengths(x)) +
    (match(unlist(x), vocabulary) - 1L) * n
  matrix(tabulate(cell, n * length(vocabulary)), n)
}


# Multiset inclusion (either direction) of `a` against every row of `y`:
# 1 = compatible, -1 = incompatible, 0 = no evidence.
.nested_resolve <- function(a, y, size = rowSums(y)) {
  common <- numeric(nrow(y))
  for (j in which(a > 0L)) common <- common + pmin.int(y[, j], a[j])
  n <- sum(a)
  (n > 0L & size > 0L) * (2L * (common == pmin.int(size, n)) - 1L)
}


# Cluster one surname block. `f` is ordered by decreasing informativeness.
# Returns a cluster number per form (NA = ambiguous and left unassigned).
.cluster_block_resolve <- function(f, frequency, assign_ambiguous) {
  k <- length(f$key)
  info <- f$informative

  names_voc <- unique(unlist(c(f$full, f$reduced)))
  init_voc <- unique(unlist(c(f$derived, f$explicit)))
  full <- .count_matrix_resolve(f$full, names_voc)
  reduced <- .count_matrix_resolve(f$reduced, names_voc)
  derived <- .count_matrix_resolve(f$derived, init_voc)
  explicit <- .count_matrix_resolve(f$explicit, init_voc)
  particles <- .count_matrix_resolve(f$particles, init_voc)
  n_full <- lengths(f$full)
  n_derived <- lengths(f$derived)

  # Do particles or compounds explain any explicit initial of this block?
  # If not (the usual case), compatibility does not depend on the context.
  static <- !any(unlist(f$explicit) %in% unlist(c(f$particles, f$tail)))

  # Explicit initials of `ids`, minus those explained by the context `ids`.
  adjust <- function(ids) {
    y <- explicit[ids, , drop = FALSE]
    if (static) return(y)
    own <- particles[ids, , drop = FALSE]
    y <- pmax(y - (rep(colSums(own), each = length(ids)) - own), 0)
    head <- match(unlist(f$head[ids]), init_voc)
    tail <- match(unlist(f$tail[ids]), init_voc)
    for (p in which(!is.na(head + tail))) {
      y[, tail[p]] <- pmax(y[, tail[p]] - (y[, head[p]] > 0), 0)
    }
    y
  }

  # Compare form `i` with the informative forms `js` (all passes at once).
  compare <- function(i, js) {
    ids <- c(i, js)
    y <- adjust(ids)
    size <- rowSums(y)
    all_full <- full[ids, , drop = FALSE]

    complete <- .nested_resolve(full[i, ], all_full, n_full[ids])
    one_sided <- if (f$compound[i]) {
      !f$compound[ids] &
        .nested_resolve(reduced[i, ], all_full, n_full[ids]) > 0L
    } else {
      f$compound[ids] &
        .nested_resolve(full[i, ], reduced[ids, , drop = FALSE]) > 0L
    }
    complete[one_sided] <- 1L

    status <- cbind(
      complete,
      .nested_resolve(derived[i, ], y, size),
      .nested_resolve(y[1L, ], derived[ids, , drop = FALSE], n_derived[ids]),
      .nested_resolve(y[1L, ], y, size)
    )
    (rowSums(status < 0L) == 0L & rowSums(status > 0L) > 0L)[-1L]
  }

  # Which forms `js` can live in the same group as `i`?
  fits <- function(i, js) {
    ok <- is.na(f$suffix[i]) | is.na(f$suffix[js]) | f$suffix[js] == f$suffix[i]
    test <- info[js]
    if (info[i] && any(test)) ok[test] <- ok[test] & compare(i, js[test])
    ok
  }

  if (static) {
    pairwise <- matrix(vapply(seq_len(k), fits, logical(k), js = seq_len(k)), k)
    diag(pairwise) <- TRUE
  }

  # Groups (labels in `g`, 0 = none) in which every member fits form `i`.
  hits <- function(i, g) {
    n <- max(g)
    if (static) return(which(tabulate(g[!pairwise[, i]], n) == 0L))
    which(vapply(seq_len(n), function(cl) {
      js <- which(g == cl)
      all(fits(i, js[js != i]))
    }, logical(1)))
  }

  # Strict greedy clustering: join the only compatible group, open a new one,
  # or stay out when several groups are compatible.
  greedy <- function(todo, g = integer(k)) {
    for (i in todo) {
      h <- hits(i, g)
      if (!length(h)) g[i] <- max(g) + 1L else if (length(h) == 1L) g[i] <- h
    }
    g
  }

  # Remove bridges and rebuild each group until the partition is stable.
  g <- greedy(which(info))
  repeat {
    placed <- which(g > 0L)
    kept <- placed[vapply(placed, function(i) length(hits(i, g)) < 2L, TRUE)]
    new <- integer(k)
    for (members in split(kept, g[kept])) {
      sub <- greedy(members)
      members <- members[sub[members] > 0L]
      new[members] <- sub[members] + max(new)
    }
    if (length(kept) == length(placed) && identical(new, g)) break
    g <- new
  }

  # Surname-only forms come last: only suffixes can tell them apart.
  rest <- which(!info)
  g <- greedy(rest[order(f$suffix[rest], f$key[rest], method = "radix")], g)

  # Reproducible numbering, following the form keys.
  labels <- setdiff(unique(g[order(f$key, method = "radix")]), 0L)
  g <- match(g, labels, nomatch = 0L)

  candidates <- lapply(seq_len(k), hits, g = g)
  out <- rep(NA_integer_, k)
  unique_hit <- lengths(candidates) == 1L
  out[unique_hit] <- unlist(candidates[unique_hit])

  if (assign_ambiguous) {
    size <- tabulate(rep(out[unique_hit], frequency[unique_hit]), length(labels))
    for (i in which(lengths(candidates) > 1L)) {
      h <- candidates[[i]]
      best <- h[size[h] == max(size[h])]
      if (length(best) == 1L) out[i] <- best
    }
  }
  structure(out, n_clusters = length(labels))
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