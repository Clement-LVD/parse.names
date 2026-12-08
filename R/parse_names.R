# Normalize a name component for comparison.
.normalize_name <- function(x) {

  valid <- !is.na(x)

  out <- rep(NA_character_, length(x))

  if (!any(valid)) {
    return(out)
  }

  z <- iconv(x[valid], from = "", to = "ASCII//TRANSLIT")
  z <- tolower(z)

  # Join apostrophe prefixes to the following name component.
  z <- gsub("([[:alpha:]])'\\s+", "\\1", z)

  # Normalize separators and punctuation.
  z <- gsub("[-]", " ", z)
  z <- gsub("[^[:alnum:]]+", " ", z)
  z <- trimws(gsub("[[:space:]]+", " ", z))

  out[valid] <- z
  out
}

# Suffixes recognized in bibliographic author names.
.suffix_re <- "^(jr|sr|ii|iii|iv|2nd|3rd|4th)$"


# Normalize recognized suffixes.
.norm_suffix <- function(key) {

  suffixes <- c(
    jr = "Jr",
    sr = "Sr",
    ii = "II",
    iii = "III",
    iv = "IV",
    `2nd` = "Jr",
    `3rd` = "III",
    `4th` = "IV"
  )

  unname(suffixes[key])
}


# Parse a batch of personal names using a flattened token stream.
#
# p: character vector of cleaned, non-empty personal names.
# hc: logical vector indicating names containing a comma.
# surname_first: "auto", "yes" or "no".
# particles: recognized surname particles.
#
# Returns one character vector per parsed component.
# Parse a batch of personal names using a flattened token stream.
.parse_persons <- function(
  p,
  hc,
  surname_first = "auto",
  particles = .particles
) {

  surname_first <- match.arg(
    surname_first,
    c("auto", "yes", "no")
  )

  if (!is.character(p) || anyNA(p) || any(!nzchar(trimws(p)))) {
    stop(
      "`p` must contain non-missing, non-empty character strings.",
      call. = FALSE
    )
  }

  np <- length(p)

  if (!np) {
  return(list(
    first = character(),
    last = character(),
    particle = character(),
    suffix = character(),
    given_tokens = character(),
    given_groups = integer()
  ))
}

  if (!is.logical(hc) || length(hc) != np || anyNA(hc)) {
    stop(
      "`hc` must be a non-missing logical vector matching `p`.",
      call. = FALSE
    )
  }

  # Separate apostrophe prefixes from surname cores.
  z <- gsub(
  "([[:alpha:]]+')\\s*([[:alpha:]])",
  "\\1 \\2",
  p,
  perl = TRUE
)

  # Tokenize all names, preserving group membership.
  z <- gsub(",", " , ", z, fixed = TRUE)
  z <- gsub("[[:space:]]+", " ", trimws(z))

  tokens <- strsplit(z, " ", fixed = TRUE)

  tok <- unlist(tokens, use.names = FALSE)
  grp <- rep.int(seq_len(np), lengths(tokens))

  # Identify comma-delimited segments within each name.
  is_comma <- tok == ","
  first_raw <- !duplicated(grp)

  group_index <- cumsum(first_raw)
  seg <- cumsum(is_comma)
  seg <- seg - seg[first_raw][group_index]

  # Remove comma tokens.
  keep <- !is_comma
  tok <- tok[keep]
  grp <- grp[keep]
  seg <- seg[keep]

  first_token <- !duplicated(grp)

  # Token positions and counts within each name.
  n <- tabulate(grp, nbins = np)
  n0 <- tabulate(grp[seg == 0L], nbins = np)
  pos <- sequence(n)

  is_last <- pos == n[grp]
  hc_token <- hc[grp]

  # Detect suffixes at the end of a name or surname field.
  key <- tolower(gsub(".", "", tok, fixed = TRUE))

  is_suffix <- grepl(.suffix_re, key) &
    pos > 1L &
    (
      is_last |
        (hc_token & seg == 0L & pos == n0[grp])
    )

  usable <- !is_suffix
  n_usable <- tabulate(grp[usable], nbins = np)

  # Locate the last non-suffix token in each name.
  last_usable <- integer(np)
  last_usable[grp[usable]] <- which(usable)

  is_initial <- .looks_like_initials(tok)
  last_is_initial <- logical(np)
  has_usable <- last_usable > 0L

  last_is_initial[has_usable] <-
    is_initial[last_usable[has_usable]]

  # Decide whether each name is surname-first.
  surname_first_group <- switch(
    surname_first,
    yes = rep(TRUE, np),
    no = rep(FALSE, np),
    auto = last_is_initial
  )

  surname_first_group <- surname_first_group &
    !hc &
    n_usable > 1L

  given_first_group <- !hc &
    !surname_first_group &
    n_usable > 1L

  # Assign token roles:
  # F = surname field; G = given name
  # S = surname; P = particle; X = suffix
  role <- rep("S", length(tok))
  role[is_suffix] <- "X"

  # Comma-separated names: "Smith, John".
  comma_name <- hc_token & usable
  role[comma_name & seg == 0L] <- "F"
  role[comma_name & seg > 0L] <- "G"

  # Surname-first names without commas: "WANG Y".
  sf_token <- surname_first_group[grp] & usable

  trailing_run <- .trail_run(
    is_initial | is_suffix,
    grp
  ) & sf_token

  # Keep at least one token in the surname field.
  trailing_run[first_token] <- FALSE

  no_initials <- which(
    surname_first_group &
      tabulate(grp[trailing_run], nbins = np) == 0L
  )

  trailing_run[last_usable[no_initials]] <- TRUE

  role[sf_token] <- "F"
  role[trailing_run] <- "G"

  # Given-first names without commas: "John Smith".
  gf_token <- given_first_group[grp] & usable

  role[gf_token] <- "G"
  role[last_usable[which(given_first_group)]] <- "S"

  # Extract leading particles from the surname field.
  particle_token <- .is_particle(
    tok,
    particles,
    mode = "both"
  )

  is_field <- role == "F"

  next_is_field <- c(
    is_field[-1L] & grp[-1L] == grp[-length(grp)],
    FALSE
  )

  # A single uppercase initial at the start of an explicit
  # surname field is also accepted as a particle.
  explicit_prefix <- hc_token &
    grepl("^[[:upper:]]$", tok)

  leading_particles <- .lead_run(
    (particle_token | explicit_prefix) &
      is_field &
      next_is_field,
    grp
  )

  role[is_field] <- "S"
  role[leading_particles] <- "P"

  # Extract trailing particles from given-first names.
  given_particles <- particle_token &
    role == "G" &
    !first_token

  sentinel <- (role == "S" | role == "X") &
    given_first_group[grp]

  given_particles[sentinel] <- TRUE

  trailing_particles <- .trail_run(
    given_particles,
    grp
  ) &
    role == "G" &
    given_first_group[grp]

  role[trailing_particles] <- "P"

  # Reconstruct parsed components.
  nodot <- gsub(".", "", tok, fixed = TRUE)

   list(
  first = .collapse(nodot, grp, role == "G", np),
  particle = .collapse(tok, grp, role == "P", np),
  last = .collapse(tok, grp, role == "S", np),
  suffix = .collapse(
    .norm_suffix(key),
    grp,
    role == "X",
    np
  ),
  given_tokens = nodot[role == "G"],
  given_groups = grp[role == "G"]
)
}



#' Parse bibliographic personal names
#'
#' Parses bibliographic author names into given names, surname
#' components, initials and suffixes. The function also derives
#' normalized representations of these components for name comparison.
#'
#' Names can be supplied in either given-name-first or surname-first
#' order. Comma-separated names are interpreted as surname-first.
#' For names without commas, the interpretation can be controlled
#' through `surname_first`.
#'
#' The parser recognizes common surname particles, apostrophe
#' prefixes, compound given names, explicit initials and suffixes.
#' It preserves the original input and provides separate fields
#' for parsed components and normalized comparison values.
#'
#' @param x A character vector of bibliographic personal names.
#'   Missing and empty values are retained in the output but are
#'   not parsed.
#'
#' @param surname_first How to interpret names without commas.
#'   One of:
#'   \describe{
#'     \item{"auto"}{Automatically detects surname-first forms
#'       when the final token consists of initials.}
#'     \item{"yes"}{Treats names without commas as surname-first.}
#'     \item{"no"}{Treats names without commas as given-name-first.}
#'   }
#'   Names containing commas are always interpreted as
#'   surname-first.
#'
#' @param particles Character vector of recognized surname
#'   particles. These are used when identifying particle
#'   components in surnames.
#'
#' @return A data frame with one row per input name and the
#'   following columns:
#'
#'   \describe{
#'     \item{original}{Original input string, unchanged.}
#'
#'     \item{first}{Parsed given-name string, including
#'       explicit initials when present.}
#'
#'     \item{last}{Surname core, excluding any separately
#'       identified particle.}
#'
#'     \item{particle}{Recognized surname particle or
#'       apostrophe prefix, when present.}
#'
#'     \item{suffix}{Recognized name suffix, standardized
#'       to forms such as `Jr`, `Sr`, `II`, `III` or `IV`.}
#'
#'     \item{type}{Name type. Currently set to `"person"`
#'       for every non-missing, non-empty input.}
#'
#'     \item{first_name}{First complete given name found.
#'       Missing when no complete given name is available.}
#'
#'     \item{first_initials}{Conventional given-name initials,
#'       with one initial per given-name token.}
#'
#'     \item{first_initials_explicit}{Initials explicitly
#'       present in the input.}
#'
#'     \item{first_initials_derived}{Conventional initials
#'       derived from complete given names, with one initial
#'       per token.}
#'
#'     \item{first_initials_explicit_norm}{Normalized form
#'       of the explicit given-name initials.}
#'
#'     \item{first_initials_derived_norm}{Normalized form
#'       of the initials derived from complete given names.}
#'
#'     \item{particle_initials}{Initials derived from the
#'       recognized surname particles.}
#'
#'     \item{first_norm}{Normalized given-name string.}
#'
#'     \item{initials_norm}{Normalized combined given-name
#'       initials.}
#'     \item{complete_initials}{All initials derived from the
#'       given names, including every component of hyphenated
#'       given names and explicit initials.}
#'
#'     \item{complete_initials_norm}{Normalized form of
#'       complete given-name initials.}
#'
#'     \item{particle_initials_norm}{Normalized surname
#'       particle initials.}
#'
#'     \item{last_norm}{Normalized complete surname,
#'       including the particle when present.}
#'
#'     \item{last_core_norm}{Normalized surname core, 
#'         excluding recognized particles and apostrophe prefixes.}
#'
#'     \item{particle_norm}{Normalized surname particle.}
#'   }
#'
#'   Normalized fields are intended for comparison and
#'   matching. They are not replacements for the original
#'   or parsed name components.
#'
#'   Missing and empty input values produce rows whose
#'   parsed fields are `NA`.
#'
#' @examples
#' x <- c(
#'   "Smith, John A.",
#'   "O'Connor, Patrick",
#'   "de la Fontaine, Jean-Pierre",
#'   "WANG Y"
#' )
#'
#' parsed <- parse_names(x)
#'
#' parsed[c(
#'   "original", "first", "particle", "last",
#'   "first_initials", "last_norm"
#' )]
#'
#' # Force surname-first interpretation without commas.
#' parse_names("Wang John", surname_first = "yes")
#'
#' # Preserve missing and empty entries.
#' parse_names(c("Smith, John", NA_character_, ""))
#'
#'
#' @export
parse_names <- function(
  x,
  surname_first = "auto",
  particles = .particles
) {

  if (!is.character(x)) {
    stop("`x` must be a character vector.", call. = FALSE)
  }

  surname_first <- match.arg(
    surname_first,
    c("auto", "yes", "no")
  )

  original <- x
  cleaned <- .clean_names(x)

  n <- length(x)

  # Initialize output columns.
  out <- data.frame(
    original = original,
    first = rep(NA_character_, n),
    last = rep(NA_character_, n),
    particle = rep(NA_character_, n),
    suffix = rep(NA_character_, n),
    type = rep(NA_character_, n),
    first_name = rep(NA_character_, n),
    first_initials = rep(NA_character_, n),
    complete_initials = rep(NA_character_, n), # including composed names, e.g., "Jean-Pierre" for "J P"
    first_initials_explicit = rep(NA_character_, n),
    first_initials_derived = rep(NA_character_, n),
    first_initials_explicit_norm = rep(NA_character_, n),
    first_initials_derived_norm = rep(NA_character_, n),
    particle_initials = rep(NA_character_, n),
    first_norm = rep(NA_character_, n),
    initials_norm = rep(NA_character_, n),
    complete_initials_norm = rep(NA_character_, n), #complete initials normalized, e.g., "Jean-Pierre" for "J P"
    particle_initials_norm = rep(NA_character_, n),
    last_norm = rep(NA_character_, n),
    last_core_norm = rep(NA_character_, n),
    particle_norm = rep(NA_character_, n),
    stringsAsFactors = FALSE
  )
names(out$original) <- names(x)
  if (!n) {
    return(out)
  }

   valid <- !is.na(cleaned) & nzchar(cleaned)

  if (any(valid)) {

    # Parse each distinct cleaned name only once.
    p <- unique(cleaned[valid])

    # Map original rows to their distinct parsed names.
    row_index <- match(cleaned[valid], p)

    hc <- grepl(",", p, fixed = TRUE)

    parsed <- .parse_persons(
      p,
      hc,
      surname_first,
      particles
    )

    derived <- .derive(
      nodot = parsed$given_tokens,
      grp = parsed$given_groups,
      np = length(p)
    )

    # Restore parsed components to the original rows.
    first <- parsed$first[row_index]
    last <- parsed$last[row_index]
    particle <- parsed$particle[row_index]
    suffix <- parsed$suffix[row_index]

    first_name <- derived$first_name[row_index]
    first_initials <- derived$first_initials[row_index]
    first_initials_explicit <- derived$first_initials_explicit[row_index]
    first_initials_derived <- derived$first_initials_derived[row_index]
    complete_initials <- derived$complete_initials[row_index] 

    # Fill parsed components.
    out$first[valid] <- first
    out$last[valid] <- last
    out$particle[valid] <- particle
    out$suffix[valid] <- suffix

    out$type[valid] <- "person"

    out$first_name[valid] <- first_name
    out$first_initials[valid] <- first_initials
    out$first_initials_explicit[valid] <- first_initials_explicit
    out$first_initials_derived[valid] <- first_initials_derived
    out$complete_initials[valid] <- complete_initials
    # Normalize given-name components.
    out$first_norm[valid] <- .normalize_name(first)

    out$initials_norm[valid] <- .normalize_name(first_initials)
    out$complete_initials_norm[valid] <- .normalize_name(complete_initials)
    out$first_initials_explicit_norm[valid] <- .normalize_name(first_initials_explicit)

    out$first_initials_derived_norm[valid] <- .normalize_name(first_initials_derived)

    # Normalize surname components separately.
    last_core_norm <- .normalize_name(last)
    particle_norm <- .normalize_name(particle)

    out$last_core_norm[valid] <- last_core_norm
    out$particle_norm[valid] <- particle_norm

    # Reconstruct the complete normalized surname.
    has_particle <- !is.na(particle_norm) &
      nzchar(particle_norm)

    has_last <- !is.na(last_core_norm) &
      nzchar(last_core_norm)

    last_norm <- last_core_norm

    has_both <- has_particle & has_last

    last_norm[has_both] <- paste(
      particle_norm[has_both],
      last_core_norm[has_both]
    )

    only_particle <- has_particle & !has_last

    last_norm[only_particle] <- particle_norm[only_particle]

    out$last_norm[valid] <- last_norm

    # Extract initials from surname particles.
    particle_initials <- gsub(
      "(^|[[:space:]-])([[:alpha:]])[[:alpha:]]*",
      "\\1\\2",
      particle,
      perl = TRUE
    )

    particle_initials <- gsub(
      "'",
      "",
      particle_initials,
      fixed = TRUE
    )

    particle_initials <- gsub(
      "-",
      " ",
      particle_initials,
      fixed = TRUE
    )

    particle_initials <- trimws(particle_initials)

    out$particle_initials[valid] <- particle_initials

    out$particle_initials_norm[valid] <-
      .normalize_name(particle_initials)
  }

  out
}