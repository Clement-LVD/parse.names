# Clustering of name forms, many surname blocks at once and without any
# block-wise matrix:
# 1. only forms of a block sharing a given name or an initial can support each
#    other: list these candidate pairs with joins and judge them all together;
# 2. strict greedy clustering then only looks at the candidates of each form.
# A particle or compound name can explain an explicit initial for other members
# of a group ("Jean-François" lets "J-F" match "J-M"): such pairs are judged
# again inside the group.

# One row per token: owner form and join key (block, token, occurrence).
.token_rows_resolve <- function(x, block, vocabulary) {
  form <- rep(seq_along(x), lengths(x))
  code <- match(unlist(x, use.names = FALSE), vocabulary)
  id <- (form - 1) * length(vocabulary) + code
  o <- order(id, method = "radix")
  nth <- integer(length(id))
  nth[o] <- sequence(rle(id[o])$lengths)
  list(form = form,
       key = ((block[form] - 1) * length(vocabulary) + code - 1) * 1000 + nth)
}

# All (a, b) form pairs whose rows of `x` and `y` share a key.
.join_resolve <- function(x, y) {
  o <- order(y$key, method = "radix")
  sorted <- y$key[o]
  first <- which(!duplicated(sorted))
  size <- diff(c(first, length(sorted) + 1L))
  hit <- match(x$key, sorted[first])
  found <- which(!is.na(hit))
  n <- size[hit[found]]
  list(a = rep(x$form[found], n),
       b = y$form[o][sequence(n, from = first[hit[found]])])
}

# One row per form, one column per token, values = number of occurrences.
.count_matrix_resolve <- function(x, vocabulary) {
  n <- length(x)
  cell <- rep(seq_len(n), lengths(x)) +
    (match(unlist(x), vocabulary) - 1L) * n
  matrix(tabulate(cell, n * length(vocabulary)), n)
}

# One row per form: codes of its i-th token in column i (NA when absent).
.slot_matrix_resolve <- function(x, vocabulary) {
  out <- matrix(NA_integer_, length(x), max(1L, lengths(x)))
  out[cbind(rep(seq_along(x), lengths(x)), sequence(lengths(x)))] <-
    match(unlist(x), vocabulary)
  out
}

# 1 = nested multisets, -1 = conflicting, 0 = no evidence.
.verdict_resolve <- function(common, n1, n2) {
  (n1 > 0L & n2 > 0L) * (2L * (common == pmin.int(n1, n2)) - 1L)
}

# Candidate pairs (lo < hi) and a function judging any of them.
.candidate_pairs_resolve <- function(f, block) {
  n <- length(block)
  names_voc <- unique(unlist(c(f$full, f$reduced)))
  voc <- c(unique(unlist(c(f$derived, f$explicit))), "")

  # Token tables, computed once.
  rows <- function(x, v = voc) .token_rows_resolve(x, block, v)

  full <- rows(f$full, names_voc)
  reduced <- rows(f$reduced, names_voc)
  derived_rows <- rows(f$derived)
  expl <- rows(f$explicit)
  particle_rows <- rows(f$particles)
  head_rows <- rows(f$head)
  tail_rows <- rows(f$tail)

  # Matrices used to judge candidate pairs.
  derived <- .count_matrix_resolve(f$derived, voc)
  explicit <- .count_matrix_resolve(f$explicit, voc)
  particles <- .count_matrix_resolve(f$particles, voc)
  head <- .slot_matrix_resolve(f$head, voc)
  tail <- .slot_matrix_resolve(f$tail, voc)

  keep <- function(r, which) lapply(r, `[`, which[r$form])
  pair_id <- function(j) (pmin.int(j$a, j$b) - 1) * n + pmax.int(j$a, j$b)
  upper <- function(j) pair_id(j)[j$a < j$b]

  full_full <- upper(.join_resolve(full, full))

  one_sided <- pair_id(.join_resolve(
    keep(reduced, f$compound),
    keep(full, !f$compound)
  ))

  cross <- .join_resolve(derived_rows, expl)

  id <- unique(c(
    full_full,
    one_sided,
    pair_id(cross)[cross$a != cross$b],
    upper(.join_resolve(expl, expl))
  ))

  lo <- as.integer((id - 1) %/% n + 1)
  hi <- as.integer(id - (lo - 1) * n)

  # Different suffixes never match.
  ok_suffix <- is.na(f$suffix[lo]) | is.na(f$suffix[hi]) |
    f$suffix[lo] == f$suffix[hi]
  id <- id[ok_suffix]
  lo <- lo[ok_suffix]
  hi <- hi[ok_suffix]

  # Complete names (context-free); a lone compound may keep its first part.
  n_full <- lengths(f$full)
  n_reduced <- lengths(f$reduced)
  count <- function(s) tabulate(match(s, id), length(id))
  status_full <- .verdict_resolve(count(full_full), n_full[lo], n_full[hi])
  head_size <- ifelse(f$compound[lo], pmin.int(n_reduced[lo], n_full[hi]),
                      pmin.int(n_full[lo], n_reduced[hi]))
  common <- count(one_sided)
  status_full[common > 0L & common == head_size] <- 1L

  # Initials of pairs `p`, without those explained by each other (context NULL)
  # or by all the forms of `context`.
  judge_slice <- function(p, context) {
    a <- lo[p]
    b <- hi[p]
    if (is.null(context)) {
      other_a <- particles[b, , drop = FALSE]
      other_b <- particles[a, , drop = FALSE]
      heads <- cbind(head[a, , drop = FALSE], head[b, , drop = FALSE])
      tails <- cbind(tail[a, , drop = FALSE], tail[b, , drop = FALSE])
    } else {
      total <- colSums(particles[context, , drop = FALSE])
      each <- rep(total, each = length(p))
      other_a <- each - particles[a, , drop = FALSE]
      other_b <- each - particles[b, , drop = FALSE]
      slots <- function(m) matrix(rep(t(m[context, , drop = FALSE]),
        each = length(p)), length(p))
      heads <- slots(head)
      tails <- slots(tail)
    }
    used <- which(colSums(!is.na(tails)) > 0L)
    adjust <- function(y, partner) {
      y <- y - partner
      y[y < 0L] <- 0L
      for (s in used) {
        k <- which(!is.na(heads[, s] + tails[, s]))
        k <- k[y[cbind(k, heads[k, s])] > 0]
        cell <- cbind(k, tails[k, s])
        y[cell] <- y[cell] - (y[cell] > 0L)
      }
      y
    }
    x <- adjust(explicit[a, , drop = FALSE], other_a)
    y <- adjust(explicit[b, , drop = FALSE], other_b)
    d1 <- derived[a, , drop = FALSE]
    d2 <- derived[b, , drop = FALSE]
    common <- function(u, v) .rowSums(pmin.int(u, v), length(p), length(voc))
    nx <- .rowSums(x, length(p), length(voc))
    ny <- .rowSums(y, length(p), length(voc))
    n1 <- .rowSums(d1, length(p), length(voc))
    n2 <- .rowSums(d2, length(p), length(voc))
    s1 <- .verdict_resolve(common(d1, y), n1, ny)
    s2 <- .verdict_resolve(common(x, d2), nx, n2)
    s3 <- .verdict_resolve(common(x, y), nx, ny)
    s0 <- status_full[p]
    s0 >= 0L & s1 >= 0L & s2 >= 0L & s3 >= 0L &
      (s0 > 0L | s1 > 0L | s2 > 0L | s3 > 0L)
  }
  judge <- function(p, context = NULL) {
    if (length(p) <= 100000L) {
      return(if (length(p)) judge_slice(p, context) else logical())
    }
    slices <- split(p, (seq_along(p) - 1L) %/% 100000L)
    unlist(lapply(slices, judge_slice, context = context), use.names = FALSE)
  }

  # Forms having an initial that a particle or compound of their block explains.
  explained <- function(x) .join_resolve(expl, x)$a

open <- logical(n)
open[c(explained(particle_rows),
  intersect(explained(tail_rows), explained(head_rows)))] <- TRUE

  list(lo = lo, hi = hi, good = judge(seq_along(id)),
       open = open[lo] | open[hi], judge = judge)
}

# Cluster forms of one or several surname blocks, `f` being ordered by block then
# by decreasing informativeness. Returns a group number per form (NA = ambiguous
# and left unassigned), numbered by surname block then smallest form key.
.cluster_forms_resolve <- function(f, block, frequency, assign_ambiguous) {
  n <- length(block)
  info <- f$informative
  suffix <- f$suffix
  pairs <- .candidate_pairs_resolve(f, block)

  from <- c(pairs$lo, pairs$hi)
  to <- c(pairs$hi, pairs$lo)
  p <- rep(seq_along(pairs$lo), 2L)
  keep <- pairs$good[p] | pairs$open[p]
  from <- from[keep]
  to <- to[keep]
  p <- p[keep]
  by_form <- function(value) split(value, structure(from,
    levels = as.character(seq_len(n)), class = "factor"))
  near <- by_form(to)
  near_pair <- by_form(p)

  g <- integer(n)        # group of each form, 0 = none
  size <- integer(n)     # number of informative members of each group
  explainers <- integer(n) # members having a particle or a compound name
  members <- list()
  n_groups <- 0L
  remover <- lengths(f$particles) > 0L | lengths(f$tail) > 0L

  # A pair can only be judged differently in a group if a third member has a
  # particle or a compound name. `m` is in group `cl`, `i` may be.
  in_context <- function(q, i, m, cl) {
    pairs$open[q] & explainers[cl] - remover[m] - (remover[i] & g[i] == cl) > 0L
  }

  # Groups (numbered above `after`) whose every member is compatible with `i`.
  hits <- function(i, after = 0L) {
    nb <- c(i, near[[i]])
    l <- g[nb]
    seen <- l > after
    if (!any(seen)) return(integer())
    u <- unique(l[seen])
    u <- u[tabulate(match(l[seen], u), length(u)) == size[u]]
    if (!length(u)) return(u)
    q <- near_pair[[i]]
    l <- l[-1L]
    exact <- pairs$open[q] & l > 0L
    exact[exact] <- in_context(q[exact], i, near[[i]][exact], l[exact])
    u <- u[!u %in% l[!exact & !pairs$good[q]]]
    for (cl in u[u %in% l[exact]]) {
      context <- c(i, members[[cl]][members[[cl]] != i])
      if (!all(pairs$judge(q[exact & l == cl], context))) u <- u[u != cl]
    }
    u
  }

  # Strict greedy clustering, in priority order: join the only compatible group,
  # open one if there is none, stay out if there are several.
  greedy <- function(todo, after = 0L) {
    for (i in todo) {
      h <- hits(i, after)
      if (length(h) > 1L) next
      if (!length(h)) {
        n_groups <<- n_groups + 1L
        h <- n_groups
        size[h] <<- 0L
        explainers[h] <<- 0L
        members[[h]] <<- integer()
      }
      g[i] <<- h
      size[h] <<- size[h] + 1L
      explainers[h] <<- explainers[h] + remover[i]
      members[[h]] <<- c(members[[h]], i)
    }
  }

  # All (form, group) couples where the form fits every member of the group.
  fitting <- function() {
    self <- which(g > 0L)
    a <- c(from, self)
    m <- c(to, self)
    q <- c(p, integer(length(self)))  # 0 = the form itself
    keep <- g[m] > 0L
    a <- a[keep]
    m <- m[keep]
    q <- q[keep]
    cl <- g[m]
    code <- (a - 1) * (n_groups + 1) + cl
    u <- unique(code)
    k <- match(code, u)
    pair <- q > 0L
    exact <- pair
    exact[pair] <- in_context(q[pair], a[pair], m[pair], cl[pair])
    bad <- pair & !exact
    bad[bad] <- !pairs$good[q[bad]]
    form <- as.integer((u - 1) %/% (n_groups + 1) + 1)
    group <- as.integer(u - (form - 1) * (n_groups + 1))
    ok <- tabulate(k, length(u)) == size[group] &
      !tabulate(k[bad], length(u))
    # Members of a group share the same context: judge their pairs at once.
    rows <- which(exact & ok[k])
    same <- ifelse(g[a[rows]] == cl[rows], -cl[rows], k[rows])
    for (r in split(rows, same)) {
      i <- a[r[1L]]
      group_members <- members[[cl[r[1L]]]]
      context <- c(if (g[i] != cl[r[1L]]) i, group_members)
      ok[k[r][!pairs$judge(q[r], context)]] <- FALSE
    }
    list(form = form[ok], group = group[ok])
  }

  greedy(which(info))

  # Remove bridges, and split again the groups whose compatibility depends on
  # their context, until nothing changes.
  repeat {
    hit <- fitting()
    bridges <- which(g > 0L & tabulate(hit$form, n) > 1L)
    for (i in bridges) {
      cl <- g[i]
      size[cl] <- size[cl] - 1L
      members[[cl]] <- members[[cl]][members[[cl]] != i]
      explainers[cl] <- sum(remover[members[[cl]]])
      g[i] <- 0L
    }
    changed <- length(bridges) > 0L
    # Groups with a context-sensitive pair, even if its explainer just left.
    inside <- pairs$open[p] & g[from] > 0L & g[from] == g[to]
    for (cl in unique(g[from[inside]])) {
      old <- sort(members[[cl]])  # sorted indices = priority order
      g[old] <- 0L
      size[cl] <- 0L
      start <- n_groups
      greedy(old, after = start)
      if (all(g[old] == start + 1L)) {  # still whole: keep its number
        g[old] <- cl
        size[cl] <- length(old)
        n_groups <- start
      } else {
        changed <- TRUE
      }
    }
    if (!changed) break
  }

  # Surname-only forms come last: only suffixes can tell them apart.
  placed <- which(g > 0L)
  group_suffix <- rep(NA_character_, n)
  named <- placed[!is.na(suffix[placed])]
  group_suffix[g[named]] <- suffix[named]
  labels <- unique(g[placed])
  in_block <- split(labels, factor(block[placed][match(labels, g[placed])],
                                   levels = seq_len(max(block))))
  no_clash <- function(i) {
    cl <- in_block[[block[i]]]
    cl[is.na(suffix[i]) | is.na(group_suffix[cl]) | group_suffix[cl] == suffix[i]]
  }
  rest <- which(!info)
  rest <- rest[order(suffix[rest], f$key[rest], method = "radix")]
  lonely <- integer()  # groups made of surname-only forms
  for (i in rest) {
    h <- no_clash(i)
    if (!length(h)) {
      h <- n_groups <- n_groups + 1L
      lonely <- c(lonely, h)
      in_block[[block[i]]] <- c(in_block[[block[i]]], h)
    }
    if (length(h) == 1L) {
      g[i] <- h
      if (!is.na(suffix[i])) group_suffix[h] <- suffix[i]
    }
  }

  # Candidate groups of every form.
  fine <- is.na(suffix[hit$form]) | is.na(group_suffix[hit$group]) |
    suffix[hit$form] == group_suffix[hit$group]
  extra <- c(rest, if (length(lonely)) which(info))
  extra_groups <- lapply(extra, function(i) {
    h <- no_clash(i)
    if (info[i]) h[h %in% lonely] else h
  })
  form <- c(hit$form[fine], rep(extra, lengths(extra_groups)))
  group <- c(hit$group[fine], unlist(extra_groups))

  n_hits <- tabulate(form, n)
  out <- rep(NA_integer_, n)
  sure <- n_hits[form] == 1L
  out[form[sure]] <- group[sure]

  if (assign_ambiguous) {
    # Uniquely largest candidate, weighted by the unambiguous occurrences.
    weight <- tabulate(rep(out, frequency), n_groups)
    o <- order(form, -weight[group], method = "radix")
    form <- form[o]
    group <- group[o]
    w <- weight[group]
    tie <- c(form[-1L] == form[-length(form)] & w[-1L] == w[-length(w)], FALSE)
    best <- !duplicated(form) & !tie & n_hits[form] > 1L
    out[form[best]] <- group[best]
  }

  levels <- unique(g[order(block, f$key, method = "radix")])
  levels <- levels[levels > 0L]
  structure(match(out, levels), n_groups = length(levels))
}