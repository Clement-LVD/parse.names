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


# last name normalization :
.normalize_surname <- function(last, particle) {

  last_core <- .normalize_name(last)
  particle_norm <- .normalize_name(particle)

  has_particle <- !is.na(particle_norm) & nzchar(particle_norm)
  has_last <- !is.na(last_core) & nzchar(last_core)

  last_norm <- last_core
  has_both <- has_particle & has_last

  last_norm[has_both] <- paste(
    particle_norm[has_both],
    last_core[has_both]
  )

  last_norm[has_particle & !has_last] <-
    particle_norm[has_particle & !has_last]

  list(
    last_norm = last_norm,
    last_core_norm = last_core,
    particle_norm = particle_norm
  )
}


# extracting particles' initials
.particle_initials <- function(particle) {

  out <- gsub(
    "(^|[[:space:]-])([[:alpha:]])[[:alpha:]]*",
    "\\1\\2",
    particle,
    perl = TRUE
  )

  out <- gsub("'", "", out, fixed = TRUE)
  out <- gsub("-", " ", out, fixed = TRUE)

  trimws(out)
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

  # Validate arguments.
  if (!is.character(x)) {
    stop("`x` must be a character vector.", call. = FALSE)
  }

  surname_first <- match.arg(
    surname_first,
    c("auto", "yes", "no")
  )

    # Initialize output.
  output_cols <- c(
    "first", "last", "particle", "suffix", "type",
    "first_name", "first_initials", "complete_initials",
    "first_initials_explicit", "first_initials_derived",
    "first_initials_explicit_norm", "first_initials_derived_norm",
    "particle_initials", "first_norm", "initials_norm",
    "complete_initials_norm", "particle_initials_norm",
    "last_norm", "last_core_norm", "particle_norm"
  )

  n <- length(x)

  out <- data.frame(
    original = unname(x),
    stringsAsFactors = FALSE
  ) 

  for (nm in output_cols) {
    out[[nm]] <- rep(NA_character_, n)
  }

  if (!n) {
    return(out)
  }

  # Clean names and identify valid entries.
  cleaned <- .clean_names(x)
  valid <- !is.na(cleaned) & nzchar(cleaned)

  if (!any(valid)) {
    return(out)
  }

  # Parse distinct names only once.
  unique_names <- unique(cleaned[valid])
  row_index <- match(cleaned[valid], unique_names)

  parsed <- .parse_persons(
    unique_names,
    hc = grepl(",", unique_names, fixed = TRUE),
    surname_first = surname_first,
    particles = particles
  )

  # Derive given-name fields.
  derived <- .derive(
    nodot = parsed$given_tokens,
    grp = parsed$given_groups,
    np = length(unique_names)
  )

  # Restore original rows.
  take <- function(z) z[row_index]

  values <- list(
    first = take(parsed$first),
    last = take(parsed$last),
    particle = take(parsed$particle),
    suffix = take(parsed$suffix),
    type = rep("person", sum(valid)),
    first_name = take(derived$first_name),
    first_initials = take(derived$first_initials),
    complete_initials = take(derived$complete_initials),
    first_initials_explicit = take(derived$first_initials_explicit),
    first_initials_derived = take(derived$first_initials_derived)
  )

  # Normalize given-name fields.
  values$first_norm <- .normalize_name(values$first)
  values$initials_norm <- .normalize_name(values$first_initials)
  values$complete_initials_norm <-
    .normalize_name(values$complete_initials)

  values$first_initials_explicit_norm <-
    .normalize_name(values$first_initials_explicit)

  values$first_initials_derived_norm <-
    .normalize_name(values$first_initials_derived)

  # Normalize surname fields.
  surname <- .normalize_surname(
    values$last,
    values$particle
  )

  values$last_norm <- surname$last_norm
  values$last_core_norm <- surname$last_core_norm
  values$particle_norm <- surname$particle_norm

  # Derive particle initials.
  values$particle_initials <- .particle_initials(values$particle)

  values$particle_initials_norm <-
    .normalize_name(values$particle_initials)

  # Fill output.
  out[valid, names(values)] <- values
  
  out
}