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
#' @param progress Print short progress messages.
#'
#' @return The input data frame with four additional columns:
#'   `clean_name`, `author_name_group`, `author_name_order_candidate`, and
#'   `author_name_resolved`. Unresolved occurrences receive separate
#'   singleton `author_name_group` values.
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
  progress = FALSE
) {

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
  if (!is.logical(progress) || length(progress) != 1L || is.na(progress)) {
    stop("`progress` must be TRUE or FALSE.", call. = FALSE)
  }

#LOGICAL VALIDATION
  stopifnot(
  is.logical(assign_ambiguous_to_largest),
  length(assign_ambiguous_to_largest) == 1L,
  !is.na(assign_ambiguous_to_largest),
  is.logical(one_letter_particle_prefix),
  length(one_letter_particle_prefix) == 1L,
  !is.na(one_letter_particle_prefix)
)

  output_cols <- c(
    "clean_name", "author_name_group", "author_name_order_candidate",
    "author_name_resolved"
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

  n <- nrow(x)
  names_x <- as.character(x[[name_col]])
  clean_name <- clean_names(names_x)
  clean_name[!is.na(clean_name) & !nzchar(clean_name)] <- NA_character_
  x$clean_name <- clean_name

  if (!n) {
    x$author_name_group <- integer()
    x$author_name_order_candidate <- logical()
    x$author_name_resolved <- character()
    return(x)
  }

  if (isTRUE(progress)) {
    cat("Parsing and deduplicating name forms...\n")
  }

  parsed <- parse_names(names_x)
  forms <- .prepare_name_forms_resolve(parsed)
  x$author_name_order_candidate <-
    .name_order_candidates_resolve(forms)[forms$id]

  frequency <- tabulate(forms$id, nbins = length(forms$key))

  if (isTRUE(progress)) {
    cat("Resolving surname blocks...\n")
  }

  form_group <- .cluster_name_forms_resolve(
  forms,
  frequency,
  assign_ambiguous_to_largest = assign_ambiguous_to_largest,
  one_letter_particle_prefix = one_letter_particle_prefix
)

  # Unresolved occurrences remain separate rows and therefore separate groups.
  name_group <- form_group[forms$id]
  unresolved <- which(is.na(name_group))
  next_group <- if (any(!is.na(name_group))) {
    max(name_group, na.rm = TRUE)
  } else {
    0L
  }
  if (length(unresolved)) {
    name_group[unresolved] <- next_group + seq_along(unresolved)
  }
  x$author_name_group <- as.integer(name_group)

  # Choose the latest valid cleaned name independently within each group.
  date_order <- if (is.null(year_col)) {
    rep(0, n)
  } else {
    .date_order_resolve(x[[year_col]])
  }
  ordered_rows <- order(
    x$author_name_group, -date_order, seq_len(n), method = "radix"
  )
  n_groups <- max(x$author_name_group)
  valid_names <- !is.na(clean_name) & nzchar(clean_name)
  x$author_name_resolved <- .representative_by_group_resolve(
    clean_name, valid_names, x$author_name_group, ordered_rows, n_groups
  )

  if (isTRUE(progress)) {
    cat("Name resolution complete: ", n_groups, " groups.\n", sep = "")
  }

  x
}


# Normalize a character vector and split it into comparison tokens.
.tokens_normalized_resolve <- function(x) {
  if (!length(x)) return(character())
  z <- .normalize_name(as.character(x))
  z <- z[!is.na(z) & nzchar(z)]
  if (!length(z)) return(character())
  unlist(strsplit(z, "[[:space:]]+", perl = TRUE), use.names = FALSE)
}


# Normalize one parsed given-name or compound-name group.
.normalize_group_resolve <- function(x) {
  .tokens_normalized_resolve(unlist(x, use.names = FALSE))
}


# Split a normalized scalar field into tokens.
.tokens_from_norm_resolve <- function(x) {
  if (length(x) != 1L || is.na(x) || !nzchar(trimws(x))) {
    return(character())
  }
  strsplit(trimws(x), "[[:space:]]+", perl = TRUE)[[1L]]
}


.vector_key_resolve <- function(x) {
  if (!length(x)) return("0")
  paste0(length(x), ":", paste(x, collapse = "\035"))
}


.groups_key_resolve <- function(x) {
  if (!length(x)) return("0")
  paste(vapply(x, .vector_key_resolve, character(1)), collapse = "\034")
}

# Find clusters compatible with a form based on suffix evidence.
.suffix_cluster_matches_resolve <- function(form_id, clusters, forms) {
  if (!length(clusters)) return(integer())

  hits <- vapply(clusters, function(members) {
    a <- forms$suffix[form_id]
    b <- forms$suffix[members]

    all(is.na(a) | is.na(b) | a == b)
  }, logical(1))

  which(hits)
}

# Build unique parsed forms while retaining their original row-to-form mapping.
.prepare_name_forms_resolve <- function(parsed) {
  required <- c(
    "last_core_norm", "first_names_components", "compound_names_norm",
    "first_initials_derived_norm", "first_initials_explicit_norm",
    "particle_initials_norm", "particle_norm", "particle", "suffix"
  )
  missing <- setdiff(required, names(parsed))
  if (length(missing)) {
    stop("Missing parser columns: ", paste(missing, collapse = ", "),
         call. = FALSE)
  }

  n <- nrow(parsed)
  last_core <- as.character(parsed$last_core_norm)
  last_core[is.na(last_core) | !nzchar(last_core)] <- NA_character_

  particle <- as.character(parsed$particle)
  particle[is.na(particle) | !nzchar(particle)] <- NA_character_

  full_groups <- lapply(seq_len(n), function(i) {
    groups <- parsed$first_names_components[[i]]
    if (!length(groups)) return(list())
    Filter(length, lapply(groups, .normalize_group_resolve))
  })

  compound_groups <- lapply(seq_len(n), function(i) {
    groups <- parsed$compound_names_norm[[i]]
    if (!length(groups)) return(list())
    Filter(length, lapply(groups, .normalize_group_resolve))
  })

  full_components <- lapply(full_groups, unlist, use.names = FALSE)
  derived <- lapply(parsed$first_initials_derived_norm,
                    .tokens_from_norm_resolve)
  explicit <- lapply(parsed$first_initials_explicit_norm,
                     .tokens_from_norm_resolve)
  particles <- lapply(parsed$particle_initials_norm,
                      .tokens_from_norm_resolve)

  particle_norm <- as.character(parsed$particle_norm)
  particle_norm[is.na(particle_norm) | !nzchar(particle_norm)] <- NA_character_

  suffix <- tolower(as.character(parsed$suffix))
  suffix[is.na(suffix) | !nzchar(suffix)] <- NA_character_

  compound_pairs <- lapply(compound_groups, .compound_pairs_resolve)

  informative <- lengths(full_components) > 0L |
    lengths(derived) > 0L | lengths(explicit) > 0L

  scalar_key <- function(z) {
    ifelse(is.na(z), "<NA>", paste0(nchar(z), ":", z))
  }

  keys <- vapply(seq_len(n), function(i) {
    if (!informative[i]) {
      return(paste(
        scalar_key(last_core[i]), scalar_key(suffix[i]), "surname_only",
        sep = "\036"
      ))
    }

    paste(
      scalar_key(last_core[i]),
      scalar_key(suffix[i]),
      scalar_key(particle_norm[i]),
      scalar_key(particle[i]),
      .groups_key_resolve(full_groups[[i]]),
      .groups_key_resolve(compound_groups[[i]]),
      .vector_key_resolve(derived[[i]]),
      .vector_key_resolve(explicit[[i]]),
      .vector_key_resolve(particles[[i]]),
      sep = "\036"
    )
  }, character(1))

  unique_keys <- unique(keys)
  first_rows <- match(unique_keys, keys)

  list(
    id = match(keys, unique_keys),
    key = unique_keys,
    last_core = last_core[first_rows],
    suffix = suffix[first_rows],
    full_groups = full_groups[first_rows],
    full_components = full_components[first_rows],
    compound_groups = compound_groups[first_rows],
    compound_pairs = compound_pairs[first_rows],
    derived = derived[first_rows],
    explicit = explicit[first_rows],
    particles = particles[first_rows],
    particle_norm = particle_norm[first_rows],
    particle = particle[first_rows],
    informative = informative[first_rows]
  )
}

# Return the optional initial pairs encoded by hyphenated given names.
# Each pair contains the first component's initial and one later initial.
.compound_pairs_resolve <- function(groups) {
  out <- list()
  for (group in groups) {
    if (length(group) < 2L) next
    head <- substr(group[1L], 1L, 1L)
    tails <- substr(group[-1L], 1L, 1L)
    for (tail in tails) {
      out[[length(out) + 1L]] <- c(head, tail)
    }
  }
  out
}


# Flag simple two-token inversions for review; never merge them automatically.
.name_order_candidates_resolve <- function(forms) {
  n <- length(forms$key)
  candidate <- rep(FALSE, n)
  simple_first <- rep(NA_character_, n)

  for (i in seq_len(n)) {
    groups <- forms$full_groups[[i]]
    if (length(groups) != 1L || length(groups[[1L]]) != 1L ||
        length(forms$derived[[i]]) != 1L ||
        length(forms$explicit[[i]]) || length(forms$particles[[i]]) ||
        !is.na(forms$suffix[i]) || is.na(forms$last_core[i]) ||
        grepl("[[:space:]]", forms$last_core[i])) {
      next
    }
    simple_first[i] <- groups[[1L]][1L]
  }

  eligible <- which(!is.na(simple_first))
  if (length(eligible) < 2L) return(candidate)

  index <- new.env(hash = TRUE, parent = emptyenv())
  for (i in eligible) {
    key <- paste(simple_first[i], forms$last_core[i], sep = "\034")
    previous <- index[[key]]
    if (is.null(previous)) {
      index[[key]] <- i
    } else {
      index[[key]] <- c(previous, i)
    }
  }

  for (i in eligible) {
    reverse_key <- paste(forms$last_core[i], simple_first[i], sep = "\034")
    matches <- index[[reverse_key]]
    candidate[i] <- !is.null(matches) && any(matches != i)
  }
  candidate
}

# Build canonical surname keys from single-letter apostrophe particles.
.grouping_surname_keys_resolve <- function(
  forms,
  one_letter_particle_prefix = TRUE
) {
  keys <- forms$last_core

  if (!one_letter_particle_prefix) {
    return(keys)
  }

  has_prefix <- !is.na(forms$particle) &
    grepl("^[[:alpha:]]'$", forms$particle)

  ids <- which(has_prefix & !is.na(keys))
  if (!length(ids)) return(keys)

  prefix <- tolower(substr(forms$particle[ids], 1L, 1L))

  pairs <- unique(data.frame(
    alias = paste0(prefix, keys[ids]),
    target = keys[ids],
    stringsAsFactors = FALSE
  ))

  targets_by_alias <- split(pairs$target, pairs$alias)

  valid <- vapply(
    targets_by_alias,
    function(x) length(unique(x)) == 1L,
    logical(1)
  )

  if (!any(valid)) return(keys)

  alias_map <- vapply(
    targets_by_alias[valid],
    function(x) unique(x)[1L],
    character(1)
  )

  resolve_key <- function(key) {
    seen <- character()

    while (!is.na(key) && key %in% names(alias_map)) {
      if (key %in% seen) break
      seen <- c(seen, key)
      key <- unname(alias_map[key])
    }

    key
  }

  valid_keys <- !is.na(keys)
  keys[valid_keys] <- vapply(
    keys[valid_keys],
    resolve_key,
    character(1)
  )

  keys
}

# Partition forms by their canonical surname key.
.surname_blocks_resolve <- function(
  forms,
  one_letter_particle_prefix = TRUE
) {
  grouping_surname <- .grouping_surname_keys_resolve(
    forms,
    one_letter_particle_prefix = one_letter_particle_prefix
  )

  surname_keys <- lapply(grouping_surname, function(x) {
    if (is.na(x) || !nzchar(x)) character() else x
  })

  valid <- which(lengths(surname_keys) > 0L)

  if (!length(valid)) {
    return(list(
      blocks = list(),
      surname_keys = surname_keys,
      grouping_surname = grouping_surname
    ))
  }

  block_id <- match(
    grouping_surname[valid],
    unique(grouping_surname[valid])
  )

  blocks <- split(valid, block_id)

  list(
    blocks = blocks,
    surname_keys = surname_keys,
    grouping_surname = grouping_surname
  )
}


# Order-independent multiset inclusion, preserving repeated initials or names.
.multiset_subset_resolve <- function(short, long) {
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


.multiset_nested_resolve <- function(x, y) {
  .multiset_subset_resolve(x, y) || .multiset_subset_resolve(y, x)
}


.compare_vectors_resolve <- function(x, y) {
  if (!length(x) || !length(y)) return(NA)
  .multiset_nested_resolve(x, y)
}


.remove_one_resolve <- function(x, value) {
  if (!length(x)) return(x)
  pos <- match(value, x)
  if (is.na(pos)) x else x[-pos]
}



# Reduce only the components after the hyphen in explicitly parsed compounds.
.reduce_compound_components_resolve <- function(full_groups, compound_groups) {
  remaining <- vapply(compound_groups, .vector_key_resolve, character(1))
  out <- character()

  for (group in full_groups) {
    key <- .vector_key_resolve(group)
    pos <- match(key, remaining)
    if (is.na(pos)) {
      out <- c(out, group)
    } else {
      out <- c(out, group[1L])
      remaining <- remaining[-pos]
    }
  }
  out
}


# Pass 1: complete names against complete names.
.compare_complete_names_resolve <- function(forms, a, b) {
  x <- forms$full_components[[a]]
  y <- forms$full_components[[b]]
  if (!length(x) || !length(y)) return(NA)

  if (.multiset_nested_resolve(x, y)) return(TRUE)

  compound_a <- length(forms$compound_groups[[a]]) > 0L
  compound_b <- length(forms$compound_groups[[b]]) > 0L

  # A compound may explain its first component against a non-compound form.
  # Two distinct compounds are never both reduced to their shared head.
  if (compound_a && !compound_b) {
    reduced <- .reduce_compound_components_resolve(
      forms$full_groups[[a]], forms$compound_groups[[a]]
    )
    if (.multiset_nested_resolve(reduced, y)) return(TRUE)
  }
  if (compound_b && !compound_a) {
    reduced <- .reduce_compound_components_resolve(
      forms$full_groups[[b]], forms$compound_groups[[b]]
    )
    if (.multiset_nested_resolve(x, reduced)) return(TRUE)
  }

  FALSE
}


# Remove initials explained by particles or compound components in the context.
# This function is applied to explicit initials only, never to derived initials.
.adjust_explicit_resolve <- function(forms, id, context) {
  out <- forms$explicit[[id]]
  if (!length(out)) return(out)

  partners <- context[context != id]
  for (other in partners) {
    for (initial in forms$particles[[other]]) {
      out <- .remove_one_resolve(out, initial)
    }
  }

  for (other in context) {
    for (pair in forms$compound_pairs[[other]]) {
      if (pair[1L] %in% out) {
        out <- .remove_one_resolve(out, pair[2L])
      }
    }
  }

  out
}


# Compare two forms in three cumulative passes. FALSE short-circuits immediately;
# NA means that a pass supplied no evidence.
.compare_name_forms_resolve <- function(forms, a, b, context) {
  if (a == b) return(TRUE)
  if (!length(intersect( forms$surname_keys[[a]],
  forms$surname_keys[[b]]))) {  return(FALSE) }

  suffix_a <- forms$suffix[a]
  suffix_b <- forms$suffix[b]
  if (!is.na(suffix_a) && !is.na(suffix_b) && suffix_a != suffix_b) {
    return(FALSE)
  }

  positive <- FALSE

  # Pass 1: complete names against complete names.
  status <- .compare_complete_names_resolve(forms, a, b)
  if (isFALSE(status)) return(FALSE)
  positive <- positive || isTRUE(status)

  # Prepare explicit initials once. Derived initials remain untouched.
  context <- unique(c(a, b, context))
  explicit_a <- .adjust_explicit_resolve(forms, a, context)
  explicit_b <- .adjust_explicit_resolve(forms, b, context)

  # Pass 2: complete-name-derived initials against the other form's explicit
  # initials. Both directions are checked when both forms contain both types.
  if (length(forms$derived[[a]]) && length(forms$explicit[[b]])) {
    status <- .compare_vectors_resolve(forms$derived[[a]], explicit_b)
    if (isFALSE(status)) return(FALSE)
    positive <- positive || isTRUE(status)
  }
  if (length(forms$derived[[b]]) && length(forms$explicit[[a]])) {
    status <- .compare_vectors_resolve(forms$derived[[b]], explicit_a)
    if (isFALSE(status)) return(FALSE)
    positive <- positive || isTRUE(status)
  }

  # Pass 3: explicit initials against explicit initials.
  if (length(forms$explicit[[a]]) && length(forms$explicit[[b]])) {
    status <- .compare_vectors_resolve(explicit_a, explicit_b)
    if (isFALSE(status)) return(FALSE)
    positive <- positive || isTRUE(status)
  }

  if (positive) TRUE else NA
}


# A candidate joins a cluster only if it matches every existing member.
# Existing members were already checked when the cluster was built, so they
# are not compared again here.
.cluster_compatible_resolve <- function(form_id, cluster, forms) {
  others <- cluster[cluster != form_id]
  if (!length(others)) return(TRUE)

  # Known suffix conflicts are cheap to detect, so check them first.
  suffix_a <- forms$suffix[form_id]
  suffix_b <- forms$suffix[others]
  if (!is.na(suffix_a) && any(!is.na(suffix_b) & suffix_b != suffix_a)) {
    return(FALSE)
  }

  informative <- others[forms$informative[others]]
  if (!length(informative)) return(TRUE)

  # Particle and compound explanations can accumulate within this candidate
  # cluster, but the candidate still needs positive evidence against each
  # informative member.
  context <- unique(c(form_id, cluster[forms$informative[cluster]]))
  for (other in informative) {
    status <- .compare_name_forms_resolve(forms, form_id, other, context)
    if (!isTRUE(status)) return(FALSE)
  }

  TRUE
}


.cluster_matches_resolve <- function(form_id, clusters, forms) {
  if (!length(clusters)) return(integer())

  which(vapply(clusters, function(cluster) {
    .cluster_compatible_resolve(form_id, cluster, forms)
  }, logical(1)))
}


# there is maybe bridges over multiples forms such as D'Angelo, Dangelo et "J. D. Angelo"


.order_informative_forms_resolve <- function(ids, forms) {
  info_count <- lengths(forms$full_components[ids]) +
    lengths(forms$derived[ids]) + lengths(forms$explicit[ids])
  has_full <- lengths(forms$full_components[ids]) > 0L
  ids[order(
    -info_count, -as.integer(has_full), forms$key[ids], method = "radix"
  )]
}


# Rebuild a cluster from its retained members. This matters when a compound
# form that explained optional initials is later identified as a bridge and
# removed: the remaining forms must still be compatible without that evidence.
.split_cluster_resolve <- function(cluster, forms) {
  ordered <- .order_informative_forms_resolve(cluster, forms)
  out <- list()
  for (form_id in ordered) {
    hits <- .cluster_matches_resolve(form_id, out, forms)
    if (!length(hits)) {
      out[[length(out) + 1L]] <- form_id
    } else if (length(hits) == 1L) {
      out[[hits]] <- c(out[[hits]], form_id)
    }
  }
  out
}

# Remove cross-cluster bridges and rebuild until every retained cluster is
# internally supported by evidence that remains inside that cluster.
.stabilize_clusters_resolve <- function(clusters, forms) {
  repeat {
    before <- lapply(clusters, sort)
    members <- unique(unlist(clusters, use.names = FALSE))

    bridges <- members[vapply(members, function(id) {
      length(.cluster_matches_resolve(id, clusters, forms)) > 1L
    }, logical(1))]

    if (length(bridges)) {
      clusters <- lapply(clusters, function(ids) {
        ids[!ids %in% bridges]
      })
      clusters <- Filter(length, clusters)
    }

    rebuilt <- unlist(
      lapply(clusters, .split_cluster_resolve, forms = forms),
      recursive = FALSE
    )
    rebuilt <- Filter(length, rebuilt)

    if (!length(bridges) &&
        identical(before, lapply(rebuilt, sort))) {
      return(rebuilt)
    }

    clusters <- rebuilt
    if (!length(clusters)) return(list())
  }
}

 

# Cluster each surname block after inexpensive exclusions and form deduplication.
.cluster_name_forms_resolve <- function(
  forms,
  frequency,
  assign_ambiguous_to_largest,
  one_letter_particle_prefix
) {
  form_group <- rep(NA_integer_, length(forms$key))
    
  surname_data <- .surname_blocks_resolve(forms,
    one_letter_particle_prefix = one_letter_particle_prefix)

  forms$surname_keys <- surname_data$surname_keys
  blocks <- surname_data$blocks
  
  if (!length(blocks)) return(form_group)

    block_keys <- vapply(blocks,
    function(ids) surname_data$grouping_surname[ids[1L]],
    character(1))
  
  blocks <- blocks[order(block_keys, method = "radix")]
  next_group <- 0L

  for (block_forms in blocks) {
    # A single distinct form needs no pairwise comparison.
    if (length(block_forms) == 1L) {
      next_group <- next_group + 1L
      form_group[block_forms] <- next_group
      next
    }

    informative <- block_forms[forms$informative[block_forms]]
    clusters <- list()

    if (length(informative)) {
      ordered <- .order_informative_forms_resolve(informative, forms)

      # Seed with the most informative forms. New forms are tested against all
      # members of a cluster; a form matching several clusters is not inserted.
      for (form_id in ordered) {
        hits <- .cluster_matches_resolve(form_id, clusters, forms)
        if (!length(hits)) {
          clusters[[length(clusters) + 1L]] <- form_id
        } else if (length(hits) == 1L) {
          clusters[[hits]] <- c(clusters[[hits]], form_id)
        }
      }

      clusters <- .stabilize_clusters_resolve(clusters, forms)
    }

    # Process forms without given-name evidence only after informative clusters
    # have been established. Known suffixes are handled before missing suffixes.
    surname_only <- block_forms[!forms$informative[block_forms]]
    if (length(surname_only)) {
      ordered <- surname_only[order(
        is.na(forms$suffix[surname_only]), forms$suffix[surname_only],
        forms$key[surname_only], method = "radix"
      )]
      for (form_id in ordered) {
        hits <- .suffix_cluster_matches_resolve(form_id, clusters, forms)
        if (length(hits) == 1L) {
          clusters[[hits]] <- c(clusters[[hits]], form_id)
        } else if (!length(hits)) {
          clusters[[length(clusters) + 1L]] <- form_id
        }
        # Multiple hits are ambiguous and are deliberately not inserted.
      }
    }

    if (!length(clusters)) next

    # Stable cluster ordering is used only for reproducible tie-breaking.
    cluster_keys <- vapply(clusters, function(ids) {
      sort(forms$key[ids], method = "radix")[1L]
    }, character(1))
    cluster_order <- order(cluster_keys, method = "radix")
    clusters <- clusters[cluster_order]
    cluster_keys <- cluster_keys[cluster_order]
    n_clusters <- length(clusters)

    # Determine every form's strict candidate clusters before assigning any
    # ambiguous form. Group sizes are frozen from unambiguous assignments.
    form_hits <- lapply(block_forms, function(form_id) {
      if (forms$informative[form_id]) {
        .cluster_matches_resolve(form_id, clusters, forms)
      } else {
        .suffix_cluster_matches_resolve(form_id, clusters, forms)
      }
    })

    local_assignment <- rep(NA_integer_, length(block_forms))
    unique_forms <- which(lengths(form_hits) == 1L)
    if (length(unique_forms)) {
      local_assignment[unique_forms] <- vapply(
        unique_forms, function(r) form_hits[[r]][1L], integer(1)
      )
    }

    group_sizes <- numeric(n_clusters)
    for (r in unique_forms) {
      g <- local_assignment[r]
      group_sizes[g] <- group_sizes[g] + frequency[block_forms[r]]
    }

    ambiguous_forms <- which(lengths(form_hits) > 1L)

if (length(ambiguous_forms) && assign_ambiguous_to_largest) {
  for (r in ambiguous_forms) {
    candidates <- form_hits[[r]]
    candidate_sizes <- group_sizes[candidates]

    best <- which(candidate_sizes == max(candidate_sizes))

    # Do not make an arbitrary assignment when the largest groups are tied.
    if (length(best) == 1L) {
      local_assignment[r] <- candidates[best]
    }
  }
}

    global_groups <- next_group + seq_len(n_clusters)
    assigned <- which(!is.na(local_assignment))
    if (length(assigned)) {
      form_group[block_forms[assigned]] <- global_groups[local_assignment[assigned]]
    }
    next_group <- next_group + n_clusters
  }

  form_group
}


# Select the latest non-missing value independently within each group.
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
