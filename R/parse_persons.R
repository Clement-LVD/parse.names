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

  # Suffix after the comma: remove the last token of the second field.
  g <- last_of(fd > 1L)
  g <- g[is_suf[g] & ng[nm[g]] >= 1L]

  # Suffix in the first field: retain at least one surname token.
  s <- last_of(fd == 1L)
  s <- s[is_suf[s] & ns[nm[s]] >= 2L]

  c(g, s)
}


# Which tokens are given names.
# - comma names: everything after the first comma;
# - plain names, surname first: the trailing run of initials;
# - plain names, given name first: everything before the first particle
#   that is followed by a surname core, else everything but the last token.
.given_mask <- function(tok, nm, fd, hc, surname_first, particles, np,
                     after_apostrophe = .after_apostrophe(tok, nm)) {
  n <- length(tok)

 if (n == 0L) {
  return(list(
    given = logical(),
    given_initials = logical(),
    parse_scenario = rep(NA_character_, np)
  ))
}

  nt <- tabulate(nm, np)[nm]
  first <- !duplicated(nm)
  last <- !duplicated(nm, fromLast = TRUE)
  plain <- !hc[nm] & nt > 1L
  given <- fd > 1L

  ini <- .looks_like_initials(gsub(".", "", tok, fixed = TRUE))
  # here avoir missing .- forms such as "Smith, J.-F. X."
  last_ini <- logical(np)
  last_ini[nm[last]] <- ini[last]

  part <- .is_particle(tok, particles,
  after_apostrophe = after_apostrophe)

  # Count non-particle tokens from the current position
  # to the end of each name.
  after <- rev(.grp_cumsum(rev(!part), rev(nm)))

  # Detect a leading particle and propagate the flag to all
  # tokens belonging to the same name.
  leading_particle <- logical(np)
  i <- which(first & part & after >= 1L)
  leading_particle[nm[i]] <- TRUE
  leading_particle <- leading_particle[nm]

  # Comma-separated names with a leading surname particle.
  sf_comma_particle <- hc[nm] & leading_particle

  # Determine surname-first parsing.
  sf_initials <- plain & surname_first == "auto" & last_ini[nm]
  sf_particle <- plain & surname_first == "auto" & leading_particle
  sf_forced <- plain & surname_first == "always"
  sf <- sf_initials | sf_particle | sf_forced

  # Surname-first: trailing initials are given names.
  tr <- .trail_run(ini, nm)
  ntr <- tabulate(nm[tr], np)[nm]
  tr[first & ntr == nt] <- FALSE
  tr[last & ntr == 0L] <- TRUE

  # Given-first: boundary is the first particle followed
  # by at least one non-particle token.
  b <- if (length(nm) == 0L || surname_first == "never") {
    integer()
  } else {
    i <- which(part & !first & after > 0L)
    i[!duplicated(nm[i])]
  }

  boundary <- rep(NA_integer_, np)
  boundary[nm[b]] <- b

  gf <- ifelse(
    is.na(boundary[nm]),
    !last,
    seq_len(n) < boundary[nm]
  )

  given[sf] <- tr[sf]

  # With a leading surname particle, the first non-particle
  # token is the surname core; subsequent tokens are given names.
  sf_particle_applied <- sf & leading_particle

  core_idx <- which(sf_particle_applied & !part)
  first_core_idx <- core_idx[!duplicated(nm[core_idx])]

  given[core_idx[!core_idx %in% first_core_idx]] <- TRUE
  given[plain & !sf] <- gf[plain & !sf]
  # In comma names, a trailing initial after a leading surname
  # particle  belongs to the given name.
  given[sf_comma_particle & last & ini] <- TRUE

  # Record the selected parsing scenario, once per name.
  parse_scenario <- rep(NA_character_, np)

  sf_initials_name <- sf_initials[first]
  sf_particle_name <- sf_particle[first]
  sf_forced_name <- sf_forced[first]
  given_first_name <- plain[first] & !sf[first]

  parse_scenario[hc] <- "comma"
  parse_scenario[sf_initials_name] <- "surname_first_initials"
  parse_scenario[sf_particle_name & !sf_initials_name] <-
    "surname_first_particle"
  parse_scenario[sf_forced_name] <- "surname_first_forced"
  parse_scenario[given_first_name] <- "given_first"

 list(
  given = given,
  given_initials = ini[given],
  parse_scenario = parse_scenario
)
}




# Which surname tokens are particles: the leading run of particle tokens,
# provided at least one surname core token remains. After a comma, a single
# capital letter in first position also counts as a particle.
.particle_mask <- function(tok, nm, given, hc, particles, np,
             after_apostrophe = .after_apostrophe(tok, nm)) {
  s <- which(!given)
  g <- nm[s]
  is_p <- .is_particle(tok[s], particles,
  after_apostrophe = after_apostrophe[s]) |
  (hc[g] & !duplicated(g) & grepl("^[[:upper:]]$", tok[s]))
  lead <- .lead_run(is_p, g)
  n_s <- tabulate(g, np)[g]
  n_lead <- tabulate(g[lead], np)[g]
  out <- logical(length(tok))
  out[s] <- lead & n_s >= 2L & n_lead < n_s
  out
}

# Parse a batch of distinct, non-empty names, fully vectorized over tokens.
#' Parse a Batch of Person Names
#'
#' Parse a vector of distinct person names into given names, surname
#' particles, surnames, and suffixes. The function supports comma-separated
#' and plain name formats, and detects name order according to the
#' `surname_first` setting.
#'
#' Parsing is vectorized over tokens and returns one result per input name.
#' The selected parsing strategy is recorded in `parse_scenario`.
#'
#' @param p Character vector of distinct, non-empty person names.
#' @param surname_first Character string specifying how surname-first
#'   names are handled:
#'   \describe{
#'     \item{"auto"}{Automatically detects surname-first forms when the
#'       final token consists of initials or when the name begins with
#'       a recognized surname particle.}
#'     \item{"always"}{Treats plain names as surname-first.}
#'     \item{"never"}{Treats plain names as given-first.}
#'   }
#'   Comma-separated names are parsed independently of this setting.
#' @param particles Character vector of recognized surname particles.
#'   Defaults to the package's internal particle list.
#'
#' @return A list containing:
#' \describe{
#'   \item{first}{Parsed given names, including initials when present.}
#'   \item{particle}{Recognized surname particles.}
#'   \item{last}{Complete surname, including recognized particles.}
#'   \item{last_core}{Surname core, excluding recognized particles.}
#'   \item{suffix}{Standardized name suffix, when recognized.}
#'   \item{parse_scenario}{Selected parsing strategy:
#'     \code{"comma"}, \code{"given_first"},
#'     \code{"surname_first_initials"},
#'     \code{"surname_first_particle"}, or
#'     \code{"surname_first_forced"}.}
#'   \item{given_tokens}{Vector of parsed given-name tokens.}
#'   \item{given_groups}{Input indices identifying the name associated
#'     with each given-name token.}
#' }
#'
#' @details
#' The function assumes that input names are distinct and non-empty.
#' Input validation, deduplication, and handling of missing or empty
#' strings are performed by higher-level functions.
#'
#' Recognized suffixes include Jr, Sr, II, III, and IV, as well as
#' common ordinal variants.
#'
#' In automatic mode, surname-first detection uses two main signals:
#' trailing initials and leading surname particles. When both signals
#' are present, the trailing-initials scenario takes precedence.
#'
#' The \code{parse_scenario} field records the strategy selected by
#' the parser; it does not measure parsing confidence or determine
#' whether the input actually represents a person.
#'
#' @keywords internal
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
  after_apostrophe <- .after_apostrophe(tok, nm)

  parsed <- .given_mask(tok, nm, tk$fd[keep], hc, surname_first,
            particles, np, after_apostrophe)
  # get mask list-results back :
  given <- parsed$given
  given_initials <- parsed$given_initials
  parse_scenario <- parsed$parse_scenario

  part <- .particle_mask(tok, nm, given, hc, particles, np,
            after_apostrophe)
  core <- !given & !part
  nodot <- gsub(".", "", tok[given], fixed = TRUE)

  list(
  first = .collapse(nodot, nm[given], np),
  last = .collapse(tok[!given], nm[!given], np),
  last_core = .collapse(tok[core], nm[core], np),
  particle = .collapse(tok[part], nm[part], np),
  suffix = suffix,
  parse_scenario = parse_scenario,
  given_tokens = nodot,
  given_groups = nm[given],
  given_initials = given_initials
)
}
