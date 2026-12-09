# Recognized suffixes (lowercase, no dots) -> standard form.
.suffix_map <- c(jr = "Jr", sr = "Sr", ii = "II", iii = "III", iv = "IV",
                 `2nd` = "Jr", `3rd` = "III", `4th` = "IV")

# One row per token: text, name index (nm), field index (fd; 1 = before
# the first comma, so plain names only have fd == 1).
.tokenize_names <- function(p) {
  fields <- strsplit(p, ",", fixed = TRUE)
  nf <- lengths(fields)
  f <- gsub("([[:alpha:]]+')\\s*([[:alpha:]])", "\\1 \\2",
            unlist(fields, use.names = FALSE), perl = TRUE)
  toks <- strsplit(f, "[[:space:]]+")
  nt <- lengths(toks)
  tok <- unlist(toks, use.names = FALSE)
  keep <- nzchar(tok)
  list(
    tok = tok[keep],
    nm = rep.int(rep.int(seq_along(p), nf), nt)[keep],
    fd = rep.int(sequence(nf), nt)[keep]
  )
}

# Rows of the suffix tokens to drop: the last given token after a comma
# (needs 2 tokens if the surname field is empty), else the last token of
# the surname field (needs 2 tokens).
.suffix_rows <- function(is_suf, nm, fd, np) {
  ns <- tabulate(nm[fd == 1L], np)
  ng <- tabulate(nm[fd > 1L], np)
  last_of <- function(sel) {
    i <- which(sel)
    i[!duplicated(nm[i], fromLast = TRUE)]
  }
  g <- last_of(fd > 1L)
  g <- g[is_suf[g] & ng[nm[g]] >= 1L + (ns[nm[g]] == 0L)]
  s <- last_of(fd == 1L)
  s <- s[is_suf[s] & ns[nm[s]] >= 2L & !nm[s] %in% nm[g]]
  c(g, s)
}

# Which tokens are given names.
# - comma names: everything after the first comma;
# - plain names, surname first: the trailing run of initials;
# - plain names, given name first: everything before the first particle
#   that is followed by a surname core, else everything but the last token.

.given_mask <- function(tok, nm, fd, hc, surname_first, particles, np) {
  n <- length(tok)
  nt <- tabulate(nm, np)[nm]
  first <- !duplicated(nm)
  last <- !duplicated(nm, fromLast = TRUE)
  plain <- !hc[nm] & nt > 1L
  given <- fd > 1L

  ini <- .looks_like_initials(tok)
  last_ini <- logical(np)
  last_ini[nm[last]] <- ini[last]

  part <- .is_particle(tok, particles)

  # Count non-particle tokens from the current position
  # to the end of each name.
  after <- rev(.grp_cumsum(rev(!part), rev(nm)))

  # Detect a leading particle and propagate the flag to all
  # tokens belonging to the same name.
  leading_particle <- logical(np)
  i <- which(first & part & after >= 2L)
  leading_particle[nm[i]] <- TRUE
  leading_particle <- leading_particle[nm]

  sf <- plain & (
    surname_first == "yes" |
      (
        surname_first == "auto" &
          (last_ini[nm] | leading_particle)
      )
  )

  # Surname-first: trailing initials are given names.
  tr <- .trail_run(ini, nm)
  ntr <- tabulate(nm[tr], np)[nm]
  tr[first & ntr == nt] <- FALSE
  tr[last & ntr == 0L] <- TRUE

  # Given-first: boundary is the first particle followed
  # by at least one non-particle token.
  b <- which(part & !first & after > 0L)
  b <- b[!duplicated(nm[b])]

  boundary <- rep(NA_integer_, np)
  boundary[nm[b]] <- b

  gf <- ifelse(
    is.na(boundary[nm]),
    !last,
    seq_len(n) < boundary[nm]
  )

  given[sf] <- tr[sf]

  # With a leading surname particle, the final token is a given name.
  sf_particle <- sf & leading_particle
  given[sf_particle & last] <- TRUE

  given[plain & !sf] <- gf[plain & !sf]

  given
}



# Which surname tokens are particles: the leading run of particle tokens,
# provided at least one surname core token remains. After a comma, a single
# capital letter in first position also counts as a particle.
.particle_mask <- function(tok, nm, given, hc, particles, np) {
  s <- which(!given)
  g <- nm[s]
  is_p <- .is_particle(tok[s], particles) |
    (hc[g] & !duplicated(g) & grepl("^[[:upper:]]$", tok[s]))
  lead <- .lead_run(is_p, g)
  n_s <- tabulate(g, np)[g]
  n_lead <- tabulate(g[lead], np)[g]
  out <- logical(length(tok))
  out[s] <- lead & n_s >= 2L & n_lead < n_s
  out
}

# Parse a batch of distinct, non-empty names, fully vectorized over tokens.
.parse_persons <- function(p, surname_first = "auto", particles = .particles) {
  np <- length(p)
  hc <- grepl(",", p, fixed = TRUE)
  tk <- .tokenize_names(p)

  suffix_of <- unname(.suffix_map[tolower(gsub(".", "", tk$tok, fixed = TRUE))])
  drop <- .suffix_rows(!is.na(suffix_of), tk$nm, tk$fd, np)
  suffix <- rep(NA_character_, np)
  suffix[tk$nm[drop]] <- suffix_of[drop]

  keep <- !seq_along(tk$tok) %in% drop
  tok <- tk$tok[keep]
  nm <- tk$nm[keep]

  given <- .given_mask(tok, nm, tk$fd[keep], hc, surname_first, particles, np)
  part <- .particle_mask(tok, nm, given, hc, particles, np)
  core <- !given & !part
  nodot <- gsub(".", "", tok[given], fixed = TRUE)

  list(
    first = .collapse(nodot, nm[given], np),
    particle = .collapse(tok[part], nm[part], np),
    last = .collapse(tok[core], nm[core], np),
    suffix = suffix,
    given_tokens = nodot,
    given_groups = nm[given]
  )
}
