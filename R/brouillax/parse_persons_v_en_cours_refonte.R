
# Recognized suffixes (lowercase, no dots) -> standard form.
.suffix_map <- c(
  jr = "Jr",
  sr = "Sr",
  ii = "II",
  iii = "III",
  iv = "IV",
  `2nd` = "Jr",
  `3rd` = "III",
  `4th` = "IV"
)


# -------------------------------------------------------------------------
# Tokenization and suffixes
# -------------------------------------------------------------------------

# One row per token:
# - tok: token text
# - nm: input name index
# - fd: comma-separated field index
.tokenize_names <- function(p) {
  fields <- strsplit(p, ",", fixed = TRUE)
  nf <- lengths(fields)

  f <- gsub(
    "([[:alpha:]]+')\\s*([[:alpha:]])",
    "\\1 \\2",
    unlist(fields, use.names = FALSE),
    perl = TRUE
  )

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


# Return the last token positions within each name.
.last_token_rows <- function(nm, select) {
  i <- which(select)
  i[!duplicated(nm[i], fromLast = TRUE)]
}


# Identify suffix tokens to remove.
#
# Suffixes after a comma are taken from the last token of the
# given-name field. Suffixes in the first field are removed only
# when at least one surname token remains.
.suffix_rows <- function(is_suffix, nm, fd, np) {
  n_surname <- tabulate(nm[fd == 1L], np)
  n_given <- tabulate(nm[fd > 1L], np)

  given_last <- .last_token_rows(nm, fd > 1L)
  given_last <- given_last[
    is_suffix[given_last] &
      n_given[nm[given_last]] >= 1L
  ]

  surname_last <- .last_token_rows(nm, fd == 1L)
  surname_last <- surname_last[
    is_suffix[surname_last] &
      n_surname[nm[surname_last]] >= 2L
  ]

  c(given_last, surname_last)
}


# -------------------------------------------------------------------------
# Token-level characteristics
# -------------------------------------------------------------------------

# TRUE for tokens representing explicit initials.
.initials_mask <- function(tok) {
  .looks_like_initials(gsub(".", "", tok, fixed = TRUE))
}


# TRUE for names beginning with a recognized surname particle,
# provided that at least one non-particle token follows.
.leading_particle_mask <- function(tok, nm, part, np) {
  if (!length(tok)) {
    return(logical(np))
  }

  first <- !duplicated(nm)

  # Number of non-particle tokens from the current position
  # to the end of each name.
  after <- rev(.grp_cumsum(rev(!part), rev(nm)))

  i <- which(first & part & after >= 1L)

  out <- logical(np)
  out[nm[i]] <- TRUE
  out
}


# -------------------------------------------------------------------------
# Name-order detection
# -------------------------------------------------------------------------

# Determine which names should be interpreted as surname-first.
#
# The returned flags are name-level logical vectors.
.surname_first_flags <- function(
    hc, n_tokens, last_initial, leading_particle, surname_first
) {
  plain <- !hc & n_tokens > 1L

  by_initials <- plain &
    surname_first == "auto" &
    last_initial

  by_particle <- plain &
    surname_first == "auto" &
    leading_particle

  forced <- plain & surname_first == "always"

  list(
    initials = by_initials,
    particle = by_particle,
    forced = forced,
    selected = by_initials | by_particle | forced
  )
}


# Identify the trailing run of initials in each name.
#
# A name made entirely of initials is not interpreted as having
# a trailing given-name sequence.
.trailing_initials_mask <- function(ini, nm, np) {
  if (!length(ini)) {
    return(logical())
  }

  first <- !duplicated(nm)
  last <- !duplicated(nm, fromLast = TRUE)
  n_tokens <- tabulate(nm, np)[nm]

  trailing <- .trail_run(ini, nm)
  n_trailing <- tabulate(nm[trailing], np)[nm]

  trailing[first & n_trailing == n_tokens] <- FALSE
  trailing[last & n_trailing == 0L] <- TRUE

  trailing
}


# Identify given-name tokens in names interpreted as given-first.
#
# The boundary is the first particle after the first token,
# provided that a non-particle surname token follows it.
.given_first_mask <- function(tok, nm, part, surname_first) {
  n <- length(tok)

  if (!n || surname_first == "never") {
    return(logical(n))
  }

  first <- !duplicated(nm)

  after <- rev(.grp_cumsum(rev(!part), rev(nm)))

  boundary_rows <- which(part & !first & after > 0L)
  boundary_rows <- boundary_rows[
    !duplicated(nm[boundary_rows])
  ]

  boundary <- rep(NA_integer_, max(nm))
  boundary[nm[boundary_rows]] <- boundary_rows

  last <- !duplicated(nm, fromLast = TRUE)

  ifelse(
    is.na(boundary[nm]),
    !last,
    seq_len(n) < boundary[nm]
  )
}


# -------------------------------------------------------------------------
# Given-name classification
# -------------------------------------------------------------------------

# Classify given-name tokens and record the parsing scenario.
#
# Comma-separated names are always surname-first.
# Plain names use the selected surname_first strategy.
.given_mask <- function(
    tok, nm, fd, hc, surname_first, particles, np
) {
  n <- length(tok)

  if (!n) {
    return(list(
      given = logical(),
      given_initials = logical(),
      parse_scenario = rep(NA_character_, np)
    ))
  }

  n_tokens <- tabulate(nm, np)[nm]
  plain_token <- !hc[nm] & n_tokens > 1L
  last <- !duplicated(nm, fromLast = TRUE)

  ini <- .initials_mask(tok)

  last_initial <- logical(np)
  last_initial[nm[last]] <- ini[last]

  part <- .is_particle(
    tok,
    particles,
    after_apostrophe = .after_apostrophe(tok, nm)
  )

  leading_particle <- .leading_particle_mask(
    tok, nm, part, np
  )

  flags <- .surname_first_flags(
    hc = hc,
    n_tokens = tabulate(nm, np),
    last_initial = last_initial,
    leading_particle = leading_particle,
    surname_first = surname_first
  )

  surname_first_name <- flags$selected
  surname_first_token <- surname_first_name[nm]

  # Comma-separated names: everything after the first comma.
  given <- fd > 1L

  # Surname-first names: trailing initials are given names.
  trailing <- .trailing_initials_mask(ini, nm, np)
  given[surname_first_token] <- trailing[surname_first_token]

  # Given-first names: everything before the surname boundary.
  given_first <- .given_first_mask(
    tok, nm, part, surname_first
  )

   given[plain_token & !surname_first_token] <- given_first[plain_token & !surname_first_token]

  # With a leading surname particle, the first non-particle
  # token is the surname core; subsequent non-particle tokens
  # are given names.
  particle_surname_first <- surname_first_token &
    leading_particle[nm]

  core_rows <- which(particle_surname_first & !part)
  first_core_rows <- core_rows[
    !duplicated(nm[core_rows])
  ]

  given[setdiff(core_rows, first_core_rows)] <- TRUE

  # In comma names with a leading surname particle, a final
  # initial belongs to the given-name field.
  comma_particle <- hc[nm] & leading_particle[nm]
  given[comma_particle & last & ini] <- TRUE

  # Record one parsing scenario per input name.
  parse_scenario <- rep(NA_character_, np)

  parse_scenario[hc] <- "comma"

  parse_scenario[flags$initials] <-
    "surname_first_initials"

  parse_scenario[
    flags$particle & !flags$initials
  ] <- "surname_first_particle"

  parse_scenario[flags$forced] <-
    "surname_first_forced"

  parse_scenario[
    !hc & !surname_first_name & tabulate(nm, np) > 1L
  ] <- "given_first"

  list(
    given = given,
    given_initials = ini[given],
    parse_scenario = parse_scenario
  )
}


# -------------------------------------------------------------------------
# Surname particle extraction
# -------------------------------------------------------------------------

# Identify the leading run of surname particles.
#
# A surname core must remain after the particle sequence.
# In comma-separated names, a single uppercase initial at the
# beginning of the surname field is also accepted as a particle.
.particle_mask <- function(tok, nm, given, hc, particles, np) {
  s <- which(!given)

  if (!length(s)) {
    return(logical(length(tok)))
  }

  g <- nm[s]

  is_particle <- .is_particle(
    tok[s],
    particles,
    after_apostrophe = .after_apostrophe(tok, nm)[s]
  )

  is_initial_particle <- hc[g] &
    !duplicated(g) &
    grepl("^[[:upper:]]$", tok[s])

  lead <- .lead_run(
    is_particle | is_initial_particle,
    g
  )

  n_surname <- tabulate(g, np)[g]
  n_leading <- tabulate(g[lead], np)[g]

  out <- logical(length(tok))
  out[s] <- lead &
    n_surname >= 2L &
    n_leading < n_surname

  out
}


# -------------------------------------------------------------------------
# Main parser
# -------------------------------------------------------------------------

#' Parse a Batch of Person Names
#'
#' Parse distinct person names into given names, surname particles,
#' surnames and suffixes.
#'
#' @param p Character vector of distinct, non-empty person names.
#' @param surname_first How to interpret names without commas:
#'   `"auto"`, `"always"` or `"never"`.
#' @param particles Character vector of recognized surname particles.
#'
#' @return A list containing parsed name components, the parsing
#'   scenario, and the token-level given-name representation.
#'
#' @details
#' Comma-separated names are always interpreted as surname-first.
#' In automatic mode, plain names are interpreted as surname-first
#' when they end in initials or begin with a recognized particle.
#'
#' The function assumes that input names are distinct and non-empty.
#' Input validation and handling of missing or empty strings are
#' performed by higher-level functions.
#'
#' @examples
#' \dontrun{
#' .parse_persons(c(
#'   "Smith, John A.",
#'   "Van der Berg John",
#'   "John van der Berg"
#' ))
#' }
#'
#' @keywords internal
.parse_persons <- function(
    p, surname_first = "auto", particles = .particles
) {
  np <- length(p)
  hc <- grepl(",", p, fixed = TRUE)

  tk <- .tokenize_names(p)

  suffix_tokens <- unname(
    .suffix_map[
      tolower(gsub(".", "", tk$tok, fixed = TRUE))
    ]
  )

  drop <- .suffix_rows(
    !is.na(suffix_tokens),
    tk$nm,
    tk$fd,
    np
  )

  suffix <- rep(NA_character_, np)
  suffix[tk$nm[drop]] <- suffix_tokens[drop]

  keep <- !seq_along(tk$tok) %in% drop

  tok <- tk$tok[keep]
  nm <- tk$nm[keep]
  fd <- tk$fd[keep]

  parsed <- .given_mask(
    tok = tok,
    nm = nm,
    fd = fd,
    hc = hc,
    surname_first = surname_first,
    particles = particles,
    np = np
  )

  given <- parsed$given

  part <- .particle_mask(
    tok = tok,
    nm = nm,
    given = given,
    hc = hc,
    particles = particles,
    np = np
  )

  core <- !given & !part
  given_tokens <- gsub(".", "", tok[given], fixed = TRUE)

  list(
    first = .collapse(given_tokens, nm[given], np),
    particle = .collapse(tok[part], nm[part], np),
    last = .collapse(tok[core], nm[core], np),
    suffix = suffix,
    parse_scenario = parsed$parse_scenario,
    given_tokens = given_tokens,
    given_groups = nm[given],
    given_initials = parsed$given_initials
  )
}
