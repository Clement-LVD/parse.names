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
  n <- sum(a)

  if (!n) return(rep(0L, nrow(y)))

  cols <- which(a > 0L)
  if (!length(cols)) return(rep(0L, nrow(y)))

  common <- integer(nrow(y))

  for (j in cols) {
    common <- common + pmin.int(y[, j], a[j])
  }

  (size > 0L) * (2L * (common == pmin.int(size, n)) - 1L)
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
    # Compare form `i` with informative forms `js`, stopping
  # each comparison as soon as an incompatibility is found.
  compare <- function(i, js) {
    ids <- c(i, js)
    y <- adjust(ids)
    size <- rowSums(y)

    all_full <- full[ids, , drop = FALSE]

    # Test 1: complete names
    complete <- .nested_resolve(full[i, ], all_full, n_full[ids])

    one_sided <- if (f$compound[i]) {
      !f$compound[ids] &
        .nested_resolve(reduced[i, ], all_full, n_full[ids]) > 0L
    } else {
      f$compound[ids] &
        .nested_resolve(full[i, ], reduced[ids, , drop = FALSE]) > 0L
    }

    complete[one_sided] <- 1L

    ok <- complete[-1L] >= 0L
    evidence <- complete[-1L] > 0L

    if (!any(ok)) return(rep(FALSE, length(js)))

    # Test 2: derived initials against explicit initials
    idx <- which(ok)
    status <- .nested_resolve(
      derived[i, ],
      y[idx + 1L, , drop = FALSE],
      size[idx + 1L]
    )

    ok[idx[status < 0L]] <- FALSE
    evidence[idx] <- evidence[idx] | status > 0L

    if (!any(ok)) return(ok)

    # Test 3: explicit initials against derived initials
    idx <- which(ok)
    rows <- idx + 1L

    status <- .nested_resolve(
      y[1L, ],
      derived[ids[rows], , drop = FALSE],
      n_derived[ids[rows]]
    )

    ok[idx[status < 0L]] <- FALSE
    evidence[idx] <- evidence[idx] | status > 0L

    if (!any(ok)) return(ok)

    # Test 4: explicit initials against explicit initials
    idx <- which(ok)
    rows <- idx + 1L

    status <- .nested_resolve(
      y[1L, ],
      y[rows, , drop = FALSE],
      size[rows]
    )

    ok[idx[status < 0L]] <- FALSE
    evidence[idx] <- evidence[idx] | status > 0L

    ok & evidence
  }

  # Which forms `js` can live in the same group as `i`?
  fits <- function(i, js) {
  ok <- is.na(f$suffix[i]) |
    is.na(f$suffix[js]) |
    f$suffix[js] == f$suffix[i]

  test <- which(ok & info[js])

  if (info[i] && length(test)) {
    ok[test] <- compare(i, js[test])
  }

  ok
}

  # create optimized groups
  # Build a list of members for each existing group.
  make_groups <- function(g) {
    ids <- which(g > 0L)

    if (!length(ids)) return(list())

    split(
      ids,
      factor(g[ids], levels = seq_len(max(g)))
    )
  }

  # Union of complete-name tokens for each group.
  make_group_full <- function(groups) {
    lapply(groups, function(ids) {
      unique(unlist(f$full[ids], use.names = FALSE))
    })
  }

# if (static) {pairwise <- matrix(vapply(seq_len(k), fits, logical(k), js = seq_len(k)), k)
#    diag(pairwise) <- TRUE}
  # Lazy pairwise cache: only used when comparisons are context-independent.
  pairwise <- if (static) new.env(hash = TRUE, parent = emptyenv()) else NULL

  fits_cached <- function(i, js) {
  if (!static) return(fits(i, js))
  if (!length(js)) return(logical())

  keys <- paste(pmin.int(i, js), pmax.int(i, js), sep = ":")

  cached <- vapply(keys, exists, logical(1),
                   envir = pairwise, inherits = FALSE)

  out <- logical(length(js))
  out[cached] <- unlist(
    mget(keys[cached], pairwise, inherits = FALSE),
    use.names = FALSE
  )

  missing <- which(!cached)

  if (length(missing)) {
    value <- fits(i, js[missing])

    for (j in seq_along(missing)) {
      assign(keys[missing[j]], value[j], envir = pairwise)
    }

    out[missing] <- value
  }

  out
}
  # end catching if missing
  
  # Groups (labels in `g`, 0 = none) in which every member fits form `i`.
  # Groups in which every member is compatible with form `i`.
  hits <- function(i, groups, group_full) {
    n <- length(groups)

    if (!n) return(integer())

    candidate <- seq_len(n)

    # Safe prefilter based on complete-name token overlap.
    if (length(f$full[[i]])) {
      has_full <- lengths(group_full) > 0L
      overlap <- logical(n)

      for (cl in which(has_full)) {
        overlap[cl] <- any(f$full[[i]] %in% group_full[[cl]])
      }

      candidate <- candidate[!has_full | overlap]
    }

    out <- integer(length(candidate))
    nh <- 0L

    for (cl in candidate) {
      js <- groups[[cl]]
      js <- js[js != i]

      if (all(fits_cached(i, js))) {
        nh <- nh + 1L
        out[nh] <- cl
      }
    }

    out[seq_len(nh)]
  }

  # Strict greedy clustering: join the only compatible group, open a new one,
  # or stay out when several groups are compatible.
 greedy <- function(todo, g = integer(k)) {
  groups <- make_groups(g)
  group_full <- make_group_full(groups)
  n <- length(groups)

  for (i in todo) {
    h <- hits(i, groups, group_full)

    if (!length(h)) {
      n <- n + 1L
      g[i] <- n
      groups[[n]] <- i
      group_full[[n]] <- unique(f$full[[i]])

    } else if (length(h) == 1L) {
      cl <- h
      g[i] <- cl
      groups[[cl]] <- c(groups[[cl]], i)
      group_full[[cl]] <- unique(c(group_full[[cl]], f$full[[i]]))
    }
  }

  g
}

  # Remove bridges and rebuild each group until the partition is stable.
  g <- greedy(which(info))

repeat {
  placed <- which(g > 0L)

  groups <- make_groups(g)
  group_full <- make_group_full(groups)

  kept <- placed[vapply(placed, function(i) {
    length(hits(i, groups, group_full)) < 2L
  }, logical(1))]

  new <- integer(k)
  offset <- 0L

  for (members in split(kept, g[kept])) {
    sub <- greedy(members)
    members <- members[sub[members] > 0L]

    if (length(members)) {
      new[members] <- sub[members] + offset
      offset <- max(new)
    }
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

  groups <- make_groups(g)
group_full <- make_group_full(groups)

candidates <- lapply(seq_len(k), function(i) { hits(i, groups, group_full)})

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
