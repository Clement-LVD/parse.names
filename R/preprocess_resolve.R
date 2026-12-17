# Preprocessing for resolve_homonyms(). No R loop over names: tokens are kept in
# flat vectors (with their owner) and split into one list element per name only
# at the end.

# One list element per owner, from values flagged with their owner (1..n).
.split_owner_resolve <- function(x, owner, n) {
  unname(split(x, structure(as.integer(owner),
    levels = as.character(seq_len(n)), class = "factor")))
}

# Length-prefixed, collapsed key of the values of each owner ("0" if none).
# Owners must be sorted. These keys deduplicate forms AND break clustering ties.
.keys_by_resolve <- function(x, owner, n, sep = "\035", count = TRUE) {
  size <- tabulate(owner, n)
  position <- sequence(size)
  out <- character(n)
  out[owner[position == 1L]] <- x[position == 1L]
  for (k in seq_len(max(0L, size))[-1L]) {
    at <- position == k
    out[owner[at]] <- paste(out[owner[at]], x[at], sep = sep)
  }
  if (count) out <- paste0(size, ":", out)
  out[size == 0L] <- "0"
  out
}

# Flatten a list (one per name) of lists (one per given name) of name parts.
.flatten_groups_resolve <- function(x) {
  groups <- unlist(unclass(x), recursive = FALSE, use.names = FALSE)
  size <- lengths(groups)
  group <- rep(seq_along(groups), size)
  list(
    part = as.character(unlist(groups, use.names = FALSE)),
    group = group,
    first = !duplicated(group),
    owner = rep(seq_along(x), lengths(x))[group],
    group_owner = rep(seq_along(x), lengths(x))
  )
}

# Space-separated tokens; initials repeat a lot, so split each string once.
.split_tokens_resolve <- function(z) {
  u <- unique(as.character(z))
  tokens <- lapply(strsplit(u, " ", fixed = TRUE), function(t) t[!is.na(t)])
  i <- match(z, u)
  owner <- rep(seq_along(u), lengths(tokens))
  keys <- .keys_by_resolve(unlist(tokens), owner, length(u))
  list(value = tokens[i], key = keys[i])
}

# Build the distinct parsed forms, sorted by decreasing informativeness.
# Because of this order, no further sorting is needed during clustering.
.prepare_forms_resolve <- function(parsed) {
  n <- nrow(parsed)
  blank_to_na <- function(z) {
    z <- as.character(z)
    z[!nzchar(z)] <- NA_character_
    z
  }
  initial <- function(x) substr(x, 1L, 1L)

  # Given names: normalize each distinct part once; a part may give 0+ tokens.
  given <- .flatten_groups_resolve(parsed$first_names_components)
  raw <- unique(given$part)
  norm <- .split_tokens_resolve(.normalize_name(raw))$value
  norm <- norm[match(given$part, raw)]
  part <- rep(seq_along(norm), lengths(norm))  # source part of each token
  token <- as.character(unlist(norm))
  owner <- given$owner[part]
  group <- given$group[part]
  head_token <- given$first[part]  # token of the first part of its given name

  compound <- .flatten_groups_resolve(parsed$compound_names_norm)
  tail <- !compound$first
  heads <- compound$part[compound$first]  # one per compound, in group order
  compound_head <- initial(heads[match(compound$group, unique(compound$group))])

  derived <- .split_tokens_resolve(parsed$first_initials_derived_norm)
  explicit <- .split_tokens_resolve(parsed$first_initials_explicit_norm)
  particles <- .split_tokens_resolve(parsed$particle_initials_norm)

  f <- list(
    last_core = blank_to_na(parsed$last_core_norm),
    suffix = blank_to_na(tolower(parsed$suffix)),
    particle = blank_to_na(parsed$particle),
    particle_norm = blank_to_na(parsed$particle_norm),
    full = .split_owner_resolve(token, owner, n),
    # Full names with each compound reduced to its first component.
    reduced = .split_owner_resolve(token[head_token], owner[head_token], n),
    compound = lengths(parsed$compound_names_norm) > 0L,
    # Optional initial pairs (head, tail) of compound names.
    head = .split_owner_resolve(compound_head[tail], compound$owner[tail], n),
    tail = .split_owner_resolve(initial(compound$part[tail]),
                                compound$owner[tail], n),
    derived = derived$value,
    explicit = explicit$value,
    particles = particles$value,
    single = tabulate(owner[!duplicated(group)], n) == 1L
  )
  n_tokens <- lengths(f$full) + lengths(f$derived) + lengths(f$explicit)
  f$informative <- n_tokens > 0L

  # Keys of the given names: one per group, then one per name.
  nested_key <- function(x, grp, group_owner) {
    ids <- unique(grp)
    k <- match(grp, ids)
    keys <- .keys_by_resolve(x, k, length(ids))
    .keys_by_resolve(keys, group_owner[ids], n, sep = "\034", count = FALSE)
  }
  scalar <- function(z) {
    out <- paste0(nchar(z), ":", z)
    out[is.na(z)] <- "<NA>"
    out
  }
  detail <- paste(
    scalar(f$particle_norm), scalar(f$particle),
    nested_key(token, group, given$group_owner),
    nested_key(compound$part, compound$group, compound$group_owner),
    derived$key, explicit$key, particles$key,
    sep = "\036"
  )
  detail[!f$informative] <- "surname_only"
  f$key <- paste(scalar(f$last_core), scalar(f$suffix), detail, sep = "\036")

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


# Forms sorted by surname key, with the bounds of each block (NA keys dropped).
.surname_blocks_resolve <- function(surname) {
  ord <- order(surname, na.last = NA, method = "radix")
  size <- rle(surname[ord])$lengths
  ends <- cumsum(size)
  list(ord = ord, starts = ends - size + 1L, ends = ends)
}
