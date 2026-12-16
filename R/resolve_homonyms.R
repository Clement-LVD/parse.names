
#' Resolve bibliographic author homonyms
#'
#' Resolve author-name variants in two passes: first from parsed name evidence,
#' then by merging name groups that share user-supplied identity identifiers.
#'
#' @param x A data frame with one row per author occurrence.
#' @param name_col Name of the column containing the original author names.
#' @param year_col Optional date or year column used to select representative
#'   values. The most recent non-missing value is preferred. If `NULL`, the
#'   first occurrence is preferred.
#' @param ambiguous How to assign a name form compatible with several strict
#'   name clusters. One of `"largest_group"`, `"keep_na"`, or
#'   `"largest_if_unique"`.
#' @param proof_of_identity_cols Character vector naming columns that contain
#'   already-cleaned identity identifiers. Values are compared exactly within
#'   each column; no trimming, case conversion, prefix removal, or other
#'   normalization is performed. `NULL` and `character()` disable this pass.
#' @param progress Print short progress messages.
#'
#' @return The input data frame with additional columns:
#'   `clean_name`, `author_name_group`, `author_name_order_candidate`,
#'   `author_resolved_id`, `author_name_resolved`, and one
#'   `resolved_<column>` for every column named in
#'   `proof_of_identity_cols`. `author_name_group` identifies the first-pass
#'   name cluster; `author_resolved_id` identifies the final group after
#'   identifier-based merging. Each `resolved_<column>` contains the most
#'   recent non-missing value of its corresponding source column within the
#'   final group.
#'
#' @details
#' The first pass compares distinct parsed name forms within surname blocks.
#' The second pass merges the resulting name groups when they share an exact,
#' non-missing value in at least one explicitly supplied identity column.
#' Values from different identity columns are never compared with each other.
#' The user is responsible for making identifiers comparable before calling
#' this function.
#'
#' **Name-comparison rules**
#'
#' | Evidence | Rule |
#' |:--|:--|
#' | Surname | `last_core_norm` must match. A one-letter apostrophe particle may also explain a leading letter in the other surname form (e.g. `O'Hara` / `Ohara`). |
#' | Suffix | Two different known suffixes are incompatible; a missing suffix does not block a match. |
#' | Complete given names | When both forms contain complete given names, their normalized components must be nested by multiset inclusion. Order is ignored. |
#' | Initials | Derived and explicit initials are compared as unordered multisets. One side may contain additional initials; neither side may contain an unexplained conflicting initial. |
#' | Compound given names | Internal initials of hyphenated given-name tokens are optional evidence. They may be omitted when comparing explicit initials if the cluster contains the corresponding compound-name evidence. |
#' | Particles | Particle initials found elsewhere in the candidate cluster may explain a form's **explicit** initials, one occurrence at a time. They never explain derived initials. |
#' | Clusters | Every form added to a cluster must be compatible with all its members. A form compatible with multiple clusters is a bridge and cannot merge them. |
#'
#' Forms compatible with exactly one cluster are assigned automatically.
#' Ambiguous forms are handled as follows:
#' * `"keep_na"`: leave the form unresolved; each occurrence receives its own
#'   singleton name group.
#' * `"largest_group"`: choose the best candidate by particle explanation,
#'   complete-name explanation, then frozen occurrence frequency. Remaining
#'   ties are broken deterministically by the cluster's lexical key.
#' * `"largest_if_unique"`: apply the same criteria, but assign only when the
#'   best candidate is unique before the deterministic tie-break.
#'
#' Ambiguous assignments do not modify strict clusters or their sizes. A
#' name-only form is not used to create a cluster. Simple two-token
#' given-name/surname inversions are flagged in
#' `author_name_order_candidate` but are never merged automatically.
#'
#' Identity columns are treated as separate namespaces. For example, a value
#' in `local_id` is compared only with values in `local_id`, not with the same
#' text in another column. When groups are merged through several identifier
#' columns, the links are transitive.
#'
#' @examples
#' authors <- data.frame(
#'   author_name = c("John Frank Brian", "Frank Brian", "J. F. Brian", "J. F. K. O'Brian"),
#'   date = c(2020, 2021, 2022, NA),
#'   local_id = c("A17", NA, "A17", NA)
#' )
#' resolve_homonyms(
#'   authors, year_col = "date",
#'   proof_of_identity_cols = "local_id"
#' )
#'
#' @export
resolve_homonyms <- function(
  x,
  name_col = "author_name",
  year_col = NULL,
  ambiguous = c("largest_group", "keep_na", "largest_if_unique"),
  proof_of_identity_cols = character(),
  progress = FALSE
) {
  ambiguous <- match.arg(ambiguous)

  if (!is.data.frame(x)) {
    stop("`x` must be a data frame.", call. = FALSE)
  }
  if (anyDuplicated(names(x))) {
    stop("`x` must have unique column names.", call. = FALSE)
  }
  if (!is.character(name_col) || length(name_col) != 1L ||
      is.na(name_col) || !nzchar(name_col) || !name_col %in% names(x)) {
    stop("`name_col` must identify one column in `x`.", call. = FALSE)
  }
  if (!is.null(year_col) &&
      (!is.character(year_col) || length(year_col) != 1L ||
       is.na(year_col) || !nzchar(year_col) || !year_col %in% names(x))) {
    stop("`year_col` must be NULL or identify one column in `x`.",
         call. = FALSE)
  }
  if (!is.null(proof_of_identity_cols) &&
      (!is.character(proof_of_identity_cols) ||
       anyNA(proof_of_identity_cols) ||
       any(!nzchar(proof_of_identity_cols)))) {
    stop("`proof_of_identity_cols` must be NULL or a character vector of column names.",
         call. = FALSE)
  }
  if (is.null(proof_of_identity_cols)) {
    proof_of_identity_cols <- character()
  }
  if (anyDuplicated(proof_of_identity_cols)) {
    stop("`proof_of_identity_cols` must not contain duplicate column names.",
         call. = FALSE)
  }
  missing_ids <- setdiff(proof_of_identity_cols, names(x))
  if (length(missing_ids)) {
    stop("Missing identifier columns: ", paste(missing_ids, collapse = ", "),
         call. = FALSE)
  }
  if (!is.logical(progress) || length(progress) != 1L || is.na(progress)) {
    stop("`progress` must be TRUE or FALSE.", call. = FALSE)
  }

  resolved_id_cols <- paste0("resolved_", proof_of_identity_cols)
  output_cols <- c(
    "clean_name", "author_name_group", "author_name_order_candidate",
    "author_resolved_id", "author_name_resolved", resolved_id_cols
  )
  collisions <- intersect(output_cols, names(x))
  if (length(collisions)) {
    stop(
      "Output columns already exist in `x`: ",
      paste(collisions, collapse = ", "),
      ". Rename or remove them before calling `resolve_homonyms()`. ",
      call. = FALSE
    )
  }

  for (nm in proof_of_identity_cols) {
    value <- x[[nm]]
    if (!is.atomic(value) || !is.null(dim(value))) {
      stop("Identity column `", nm, "` must be an atomic vector.",
           call. = FALSE)
    }
  }

  n <- nrow(x)
  names_x <- as.character(x[[name_col]])
  clean_name <- clean_names(names_x)
  clean_name[!is.na(clean_name) & !nzchar(clean_name)] <- NA_character_
  x$clean_name <- clean_name

  if (!n) {
    x$author_name_group <- integer()
    x$author_name_order_candidate <- logical()
    x$author_resolved_id <- integer()
    x$author_name_resolved <- character()
    for (i in seq_along(proof_of_identity_cols)) {
      x[[resolved_id_cols[i]]] <- x[[proof_of_identity_cols[i]]]
    }
    return(x)
  }

  if (isTRUE(progress)) {
    cat("Pass 1/2: resolving name forms...\n")
  }

  parsed <- parse_names(names_x)
  forms <- .prepare_name_forms_resolve(parsed)
  x$author_name_order_candidate <-
    .name_order_candidates_resolve(forms)[forms$id]
  frequency <- tabulate(forms$id, nbins = length(forms$key))
  form_group <- .cluster_name_forms_resolve(
    forms, frequency, ambiguous = ambiguous
  )

  # Unresolved occurrences remain separate singletons. Identical surname-only
  # or missing-name rows are not assumed to represent the same person.
  name_group <- form_group[forms$id]
  unresolved <- which(is.na(name_group))
  n_name_groups <- if (any(!is.na(name_group))) {
    max(name_group, na.rm = TRUE)
  } else {
    0L
  }
  if (length(unresolved)) {
    name_group[unresolved] <- n_name_groups + seq_along(unresolved)
    n_name_groups <- n_name_groups + length(unresolved)
  }
  x$author_name_group <- as.integer(name_group)

  if (isTRUE(progress)) {
    cat("Pass 1/2 complete: ", n_name_groups,
        " name groups. Pass 2/2: merging identity columns...\n", sep = "")
  }

  # Identity values are compared exactly within their own source column.
  # Conversion to character provides a common key representation for factors
  # and numeric vectors; no text normalization is performed.
  identity_values <- lapply(proof_of_identity_cols, function(nm) {
    value <- x[[nm]]
    key <- as.character(value)
    key[is.na(value) | is.na(key) | !nzchar(key)] <- NA_character_
    key
  })
  names(identity_values) <- proof_of_identity_cols

  uf <- .union_find_resolve(n_name_groups)
  for (nm in proof_of_identity_cols) {
    ids <- identity_values[[nm]]
    rows <- which(!is.na(ids))
    if (!length(rows)) next

    first_group <- new.env(hash = TRUE, parent = emptyenv())
    for (i in rows) {
      key <- paste0("ID:", ids[[i]])
      previous <- first_group[[key]]
      current <- name_group[[i]]
      if (is.null(previous)) {
        first_group[[key]] <- current
      } else {
        uf$union(previous, current)
      }
    }
  }

  roots <- vapply(name_group, uf$find, integer(1))
  author_resolved_id <- match(roots, unique(roots))
  x$author_resolved_id <- as.integer(author_resolved_id)

  # Choose representatives independently for the name and each identity
  # column. Ties in date are resolved by original row order.
  date_order <- if (is.null(year_col)) {
    rep(0, n)
  } else {
    .date_order_resolve(x[[year_col]])
  }
  ordered_rows <- order(
    author_resolved_id, -date_order, seq_len(n), method = "radix"
  )
  n_authors <- max(author_resolved_id)

  valid_names <- !is.na(clean_name) & nzchar(clean_name)
  x$author_name_resolved <- .representative_by_group_resolve(
    clean_name, valid_names, author_resolved_id, ordered_rows, n_authors
  )

  for (i in seq_along(proof_of_identity_cols)) {
    source_col <- proof_of_identity_cols[i]
    source_values <- x[[source_col]]
    source_keys <- identity_values[[source_col]]
    valid_ids <- !is.na(source_keys)
    x[[resolved_id_cols[i]]] <- .representative_by_group_resolve(
      source_values, valid_ids, author_resolved_id, ordered_rows, n_authors
    )
  }

  x
}


# Normalize complete given-name components. Punctuation and accents are
# normalized consistently with the parser's *_norm fields.
.normalize_given_component_resolve <- function(x) {
  if (!length(x)) return(character())
  x <- iconv(as.character(x), from = "", to = "ASCII//TRANSLIT")
  x <- x[!is.na(x)]
  if (!length(x)) return(character())
  x <- tolower(x)
  x <- gsub("([[:alpha:]])'\\s+", "\\1", x, perl = TRUE)
  x <- gsub("[^[:alnum:]]+", " ", x, perl = TRUE)
  x <- trimws(gsub("[[:space:]]+", " ", x, perl = TRUE))
  out <- unlist(strsplit(x, "[[:space:]]+", perl = TRUE), use.names = FALSE)
  out[!is.na(out) & nzchar(out)]
}


.tokens_from_norm_resolve <- function(x) {
  if (!length(x) || is.na(x) || !nzchar(x)) return(character())
  strsplit(trimws(x), "[[:space:]]+", perl = TRUE)[[1L]]
}


# Multiset inclusion: order is ignored, but repeated values are preserved.
.initials_subset_resolve <- function(short, long) {
  if (!length(short)) return(TRUE)
  if (length(short) > length(long)) return(FALSE)
  remaining <- long
  for (value in short) {
    pos <- match(value, remaining)
    if (is.na(pos)) return(FALSE)
    remaining <- remaining[-pos]
  }
  TRUE
}


.remove_one_resolve <- function(x, value) {
  if (!length(x)) return(x)
  pos <- match(value, x)
  if (is.na(pos)) x else x[-pos]
}


.count_multiset_overlap_resolve <- function(x, y) {
  remaining <- y
  count <- 0L
  for (value in x) {
    pos <- match(value, remaining)
    if (!is.na(pos)) {
      count <- count + 1L
      remaining <- remaining[-pos]
    }
  }
  count
}


.prepare_name_forms_resolve <- function(parsed) {
  required <- c(
    "last_core_norm", "first_names_norm", "first_names_components",
    "first_initials_derived_norm", "first_initials_explicit_norm",
    "particle_initials_norm", "particle_norm", "particle", "suffix"
  )
  missing <- setdiff(required, names(parsed))
  if (length(missing)) {
    stop("Missing parser columns: ", paste(missing, collapse = ", "),
         call. = FALSE)
  }

  n <- nrow(parsed)
  last <- as.character(parsed$last_core_norm)
  last[is.na(last) | !nzchar(last)] <- NA_character_

  full_groups <- lapply(seq_len(n), function(i) {
    groups <- parsed$first_names_components[[i]]
    if (length(groups)) {
      groups <- lapply(groups, .normalize_given_component_resolve)
    } else {
      # Fallback for parsed objects without the nested component list.
      fallback <- parsed$first_names_norm[[i]]
      groups <- lapply(fallback, .normalize_given_component_resolve)
    }
    Filter(length, groups)
  })
  full_components <- lapply(full_groups, unlist, use.names = FALSE)
  derived <- lapply(parsed$first_initials_derived_norm, .tokens_from_norm_resolve)
  explicit <- lapply(parsed$first_initials_explicit_norm, .tokens_from_norm_resolve)
  particles <- lapply(parsed$particle_initials_norm, .tokens_from_norm_resolve)

  particle_norm <- as.character(parsed$particle_norm)
  particle_raw <- as.character(parsed$particle)
  suffix <- tolower(as.character(parsed$suffix))
  suffix[is.na(suffix) | !nzchar(suffix)] <- NA_character_
  particle_alias <- rep(NA_character_, n)
  one_letter_particle <- !is.na(particle_norm) &
    !is.na(particle_raw) & grepl("^[[:alpha:]]'$", particle_raw) &
    grepl("^[[:alpha:]]$", particle_norm) & lengths(particles) == 1L
  particle_alias[one_letter_particle] <- vapply(
    particles[one_letter_particle], `[[`, character(1), 1L
  )

  vector_key <- function(z) {
    if (!length(z)) "\002" else paste(z, collapse = "\035")
  }
  groups_key <- vapply(full_groups, function(groups) {
    if (!length(groups)) return("\002")
    paste(vapply(groups, vector_key, character(1)), collapse = "\034")
  }, character(1))
  scalar_key <- function(z) {
    z[is.na(z)] <- "\001"
    z
  }
  keys <- paste(
    scalar_key(last), scalar_key(suffix), groups_key,
    vapply(derived, vector_key, character(1)),
    vapply(explicit, vector_key, character(1)),
    vapply(particles, vector_key, character(1)),
    sep = "\036"
  )

  unique_keys <- unique(keys)
  first_rows <- match(unique_keys, keys)
  list(
    id = match(keys, unique_keys),
    key = unique_keys,
    last = last[first_rows],
    suffix = suffix[first_rows],
    full_groups = full_groups[first_rows],
    full_components = full_components[first_rows],
    derived = derived[first_rows],
    explicit = explicit[first_rows],
    particles = particles[first_rows],
    particle_alias = particle_alias[first_rows]
  )
}


# Flag simple two-token inversions (e.g. "John Wang" / "Wang John")
# for review. These candidates are diagnostic only and are never merged.
.name_order_candidates_resolve <- function(forms) {
  n <- length(forms$key)
  candidate <- rep(FALSE, n)
  simple_first <- rep(NA_character_, n)

  for (i in seq_len(n)) {
    groups <- forms$full_groups[[i]]
    if (length(groups) != 1L || length(groups[[1L]]) != 1L ||
        length(forms$derived[[i]]) != 1L ||
        length(forms$explicit[[i]]) || length(forms$particles[[i]]) ||
        !is.na(forms$suffix[i]) || is.na(forms$last[i]) ||
        grepl("[[:space:]]", forms$last[i])) {
      next
    }
    simple_first[i] <- groups[[1L]][1L]
  }

  eligible <- which(!is.na(simple_first))
  if (length(eligible) < 2L) return(candidate)

  index <- new.env(hash = TRUE, parent = emptyenv())
  for (i in eligible) {
    key <- paste(simple_first[i], forms$last[i], sep = "\034")
    previous <- index[[key]]
    if (is.null(previous)) {
      index[[key]] <- i
    } else {
      index[[key]] <- c(previous, i)
    }
  }

  for (i in eligible) {
    reverse_key <- paste(forms$last[i], simple_first[i], sep = "\034")
    matches <- index[[reverse_key]]
    candidate[i] <- !is.null(matches) && any(matches != i)
  }
  candidate
}


.union_find_resolve <- function(n) {
  parent <- seq_len(n)
  rank <- integer(n)

  find_root <- function(i) {
    root <- i
    while (parent[root] != root) root <- parent[root]
    while (parent[i] != i) {
      next_i <- parent[i]
      parent[i] <<- root
      i <- next_i
    }
    root
  }

  union <- function(a, b) {
    root_a <- find_root(a)
    root_b <- find_root(b)
    if (root_a == root_b) return(invisible(NULL))
    if (rank[root_a] < rank[root_b]) {
      parent[root_a] <<- root_b
    } else if (rank[root_a] > rank[root_b]) {
      parent[root_b] <<- root_a
    } else {
      parent[root_b] <<- root_a
      rank[root_a] <<- rank[root_a] + 1L
    }
    invisible(NULL)
  }

  list(find = find_root, union = union)
}


# Forms sharing a core surname are candidates. A single-letter apostrophe
# particle also contributes one alias (O' + Hara -> Ohara).
.surname_blocks_resolve <- function(forms) {
  n <- length(forms$key)
  valid <- which(!is.na(forms$last) & nzchar(forms$last))
  block <- rep(NA_integer_, n)
  if (!length(valid)) return(block)

  uf <- .union_find_resolve(n)
  key_owner <- new.env(hash = TRUE, parent = emptyenv())
  for (i in valid) {
    keys <- paste0("S:", forms$last[i])
    if (!is.na(forms$particle_alias[i])) {
      keys <- c(keys, paste0("S:", forms$particle_alias[i], forms$last[i]))
    }
    for (key in unique(keys)) {
      previous <- key_owner[[key]]
      if (is.null(previous)) {
        key_owner[[key]] <- i
      } else {
        uf$union(i, previous)
      }
    }
  }

  roots <- vapply(valid, uf$find, integer(1))
  block[valid] <- match(roots, unique(roots))
  block
}


# Pairwise checks that do not depend on cluster-level evidence.
.make_name_checker_resolve <- function(forms) {
  cache <- new.env(hash = TRUE, parent = emptyenv())

  function(i, j) {
    if (i == j) return(TRUE)
    lo <- min(i, j)
    hi <- max(i, j)
    key <- paste0(lo, ":", hi)
    cached <- cache[[key]]
    if (!is.null(cached)) return(cached)

    li <- forms$last[i]
    lj <- forms$last[j]
    si <- forms$suffix[i]
    sj <- forms$suffix[j]
    compatible <- FALSE

    surname_ok <- FALSE
    if (!is.na(li) && !is.na(lj)) {
      if (isTRUE(li == lj)) {
        surname_ok <- TRUE
      } else {
        ai <- forms$particle_alias[i]
        aj <- forms$particle_alias[j]
        surname_ok <-
          (!is.na(ai) && isTRUE(lj == paste0(ai, li))) ||
          (!is.na(aj) && isTRUE(li == paste0(aj, lj)))
      }
    }

    suffix_ok <- is.na(si) || is.na(sj) || isTRUE(si == sj)
    if (surname_ok && suffix_ok) {
      full_i <- forms$full_components[[i]]
      full_j <- forms$full_components[[j]]
      compatible <- !length(full_i) || !length(full_j) ||
        .initials_subset_resolve(full_i, full_j) ||
        .initials_subset_resolve(full_j, full_i)
    }

    cache[[key]] <- compatible
    compatible
  }
}


# Initials inside a hyphenated complete given-name token, except its first
# component, are optional evidence for interpreting explicit initials.
.compound_optional_initials_resolve <- function(forms, members) {
  out <- character()
  for (id in members) {
    groups <- forms$full_groups[[id]]
    for (group in groups) {
      if (length(group) > 1L) {
        out <- c(out, substring(group[-1L], 1L, 1L))
      }
    }
  }
  out
}


# Test whether one form can join a cluster using all evidence accumulated by
# that cluster (including evidence supplied by the candidate form itself).
.cluster_compatible_resolve <- function(form_id, cluster, forms, base_compatible) {
  members <- unique(c(cluster, form_id))
  if (length(cluster) && !all(vapply(
    cluster, function(id) base_compatible(form_id, id), logical(1)
  ))) {
    return(FALSE)
  }

  optional_compound <- .compound_optional_initials_resolve(forms, members)
  total_initials <- lapply(members, function(id) {
    c(forms$derived[[id]], forms$explicit[[id]])
  })
  minimum_initials <- lapply(seq_along(members), function(i) {
    id <- members[i]
    explicit <- forms$explicit[[id]]

    # Compound components are optional only for explicit initials.
    for (value in optional_compound) {
      explicit <- .remove_one_resolve(explicit, value)
    }

    # Particles from other forms can explain explicit initials in this form.
    # The form's own particle never explains its own explicit initials.
    other_members <- members[-i]
    for (other in other_members) {
      for (value in forms$particles[[other]]) {
        explicit <- .remove_one_resolve(explicit, value)
      }
    }
    c(forms$derived[[id]], explicit)
  })

  candidate_pos <- match(form_id, members)
  candidate_total <- total_initials[[candidate_pos]]
  candidate_minimum <- minimum_initials[[candidate_pos]]

  for (i in seq_along(members)) {
    if (i == candidate_pos) next
    other_total <- total_initials[[i]]
    if (!length(candidate_total) || !length(other_total)) next

    # Optional letters are removed only from the side that needs to be the
    # subset. Keeping the other side intact avoids deleting shared evidence.
    if (!.initials_subset_resolve(candidate_minimum, other_total) &&
        !.initials_subset_resolve(minimum_initials[[i]], candidate_total)) {
      return(FALSE)
    }
  }

  TRUE
}


.cluster_matches_resolve <- function(form_id, clusters, forms, base_compatible) {
  hits <- integer(length(clusters))
  n_hits <- 0L
  for (g in seq_along(clusters)) {
    if (.cluster_compatible_resolve(
      form_id, clusters[[g]], forms, base_compatible
    )) {
      n_hits <- n_hits + 1L
      hits[n_hits] <- g
    }
  }
  hits[seq_len(n_hits)]
}


.cluster_name_forms_resolve <- function(forms, frequency, ambiguous) {
  n_forms <- length(forms$key)
  form_group <- rep(NA_integer_, n_forms)
  block <- .surname_blocks_resolve(forms)
  valid_blocks <- unique(block[!is.na(block)])
  if (!length(valid_blocks)) return(form_group)

  blocks <- lapply(valid_blocks, function(b) which(block == b))
  block_keys <- vapply(blocks, function(ids) {
    sort(forms$last[ids], method = "radix")[1L]
  }, character(1))
  blocks <- blocks[order(block_keys, method = "radix")]

  base_compatible <- .make_name_checker_resolve(forms)
  next_group <- 0L

  for (block_forms in blocks) {
    informative <- block_forms[
      lengths(forms$full_components[block_forms]) > 0L |
        lengths(forms$derived[block_forms]) > 0L |
        lengths(forms$explicit[block_forms]) > 0L
    ]
    if (!length(informative)) next

    info_count <- lengths(forms$full_components[informative]) +
      lengths(forms$derived[informative]) +
      lengths(forms$explicit[informative])
    has_full <- lengths(forms$full_components[informative]) > 0L
    form_order <- order(
      -info_count,
      -as.integer(has_full),
      forms$key[informative],
      method = "radix"
    )
    ordered_forms <- informative[form_order]

    # Greedy deterministic clique construction. A form is added only when
    # it matches every member of exactly one existing cluster.
    clusters <- list()
    for (form_id in ordered_forms) {
      hits <- .cluster_matches_resolve(form_id, clusters, forms, base_compatible)
      if (length(hits) == 1L) {
        g <- hits[1L]
        clusters[[g]] <- c(clusters[[g]], form_id)
      } else if (!length(hits)) {
        clusters[[length(clusters) + 1L]] <- form_id
      }
      # Multiple hits indicate a bridge: do not insert it into any cluster.
    }

    if (!length(clusters)) next

    # A form inserted earlier can become a bridge after a later cluster is
    # created. Remove such members, repeating until every retained member
    # belongs to exactly one compatible cluster.
    repeat {
      members <- unique(unlist(clusters, use.names = FALSE))
      bridges <- integer()
      for (form_id in members) {
        if (length(.cluster_matches_resolve(form_id, clusters, forms, base_compatible)) > 1L) {
          bridges <- c(bridges, form_id)
        }
      }
      if (!length(bridges)) break
      clusters <- lapply(clusters, function(z) z[!z %in% bridges])
      clusters <- Filter(length, clusters)
      if (!length(clusters)) break
    }
    if (!length(clusters)) next

    # Stable cluster ordering is used only for reproducible tie-breaking.
    cluster_keys <- vapply(clusters, function(z) {
      sort(forms$key[z], method = "radix")[1L]
    }, character(1))
    cluster_order <- order(cluster_keys, method = "radix")
    clusters <- clusters[cluster_order]
    cluster_keys <- cluster_keys[cluster_order]
    n_clusters <- length(clusters)

    form_matches <- lapply(block_forms, function(form_id) {
      .cluster_matches_resolve(form_id, clusters, forms, base_compatible)
    })
    names(form_matches) <- as.character(block_forms)
    hits <- lengths(form_matches)

    local_assignment <- rep(NA_integer_, length(block_forms))
    unique_forms <- which(hits == 1L)
    if (length(unique_forms)) {
      local_assignment[unique_forms] <- vapply(
        unique_forms, function(r) form_matches[[r]][1L], integer(1)
      )
    }

    # Freeze frequencies before assigning ambiguous forms.
    group_sizes <- numeric(n_clusters)
    if (length(unique_forms)) {
      for (r in unique_forms) {
        g <- local_assignment[r]
        form_id <- block_forms[r]
        group_sizes[g] <- group_sizes[g] + frequency[form_id]
      }
    }

    ambiguous_forms <- which(hits > 1L)
    if (length(ambiguous_forms) && ambiguous != "keep_na") {
      for (r in ambiguous_forms) {
        form_id <- block_forms[r]
        candidates <- form_matches[[r]]
        explicit <- forms$explicit[[form_id]]

        particle_score <- vapply(candidates, function(g) {
          cluster_particles <- unlist(
            forms$particles[clusters[[g]]], use.names = FALSE
          )
          .count_multiset_overlap_resolve(explicit, cluster_particles)
        }, integer(1))

        full_name_score <- vapply(candidates, function(g) {
          members <- clusters[[g]]
          explained <- unlist(forms$particles[members], use.names = FALSE)
          remaining <- explicit
          for (value in explained) {
            remaining <- .remove_one_resolve(remaining, value)
          }
          any(vapply(members, function(member) {
            derived <- forms$derived[[member]]
            length(derived) > 0L &&
              .initials_subset_resolve(derived, remaining)
          }, logical(1)))
        }, logical(1))

        candidate_sizes <- group_sizes[candidates]
        candidate_order <- order(
          -particle_score,
          -as.integer(full_name_score),
          -candidate_sizes,
          cluster_keys[candidates],
          method = "radix"
        )
        best <- candidate_order[1L]

        if (ambiguous == "largest_group") {
          local_assignment[r] <- candidates[best]
        } else {
          tied <- which(
            particle_score == particle_score[best] &
              full_name_score == full_name_score[best] &
              candidate_sizes == candidate_sizes[best]
          )
          if (length(tied) == 1L) {
            local_assignment[r] <- candidates[best]
          }
        }
      }
    }

    global_groups <- next_group + seq_len(n_clusters)
    for (r in seq_along(block_forms)) {
      g <- local_assignment[r]
      if (!is.na(g)) form_group[block_forms[r]] <- global_groups[g]
    }
    next_group <- next_group + n_clusters
  }

  form_group
}


# Select the latest non-missing value independently within each final group.
# Indexing the source vector preserves its storage type and attributes.
.representative_by_group_resolve <- function(
  values, valid, group, ordered_rows, n_groups
) {
  out <- values[rep(NA_integer_, n_groups)]
  rows <- ordered_rows[valid[ordered_rows]]
  if (length(rows)) {
    selected <- rows[!duplicated(group[rows])]
    out[group[selected]] <- values[selected]
  }
  out[group]
}


.date_order_resolve <- function(x) {
  if (inherits(x, "Date")) return(as.numeric(x))
  if (inherits(x, c("POSIXct", "POSIXlt"))) {
    return(as.numeric(as.Date(x)))
  }

  z <- as.character(x)
  out <- suppressWarnings(as.numeric(z))
  needs_date <- is.na(out) & !is.na(z) & nzchar(trimws(z))
  if (any(needs_date)) {
    parsed <- tryCatch(
      suppressWarnings(as.Date(z[needs_date])),
      error = function(e) as.Date(rep(NA_character_, sum(needs_date)))
    )
    out[needs_date] <- as.numeric(parsed)
  }
  out[is.na(out)] <- -Inf
  out
}
