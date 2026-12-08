# Output columns, in order (after `original`).
.out_cols <- c(
  "first", "last", "particle", "suffix", "type", "first_name",
  "first_initials", "complete_initials",
  "first_initials_explicit", "first_initials_derived",
  "first_initials_explicit_norm", "first_initials_derived_norm",
  "particle_initials", "first_norm", "initials_norm",
  "complete_initials_norm", "particle_initials_norm",
  "last_norm", "last_core_norm", "particle_norm"
)

# Normalized column <- raw column it is computed from.
.norm_map <- c(
  first_norm = "first",
  initials_norm = "first_initials",
  complete_initials_norm = "complete_initials",
  first_initials_explicit_norm = "first_initials_explicit",
  first_initials_derived_norm = "first_initials_derived",
  particle_initials_norm = "particle_initials",
  last_core_norm = "last",
  particle_norm = "particle"
)

# Normalize a name component for comparison (NA stays NA).
.normalize_name <- function(x) {
  z <- tolower(iconv(x, from = "", to = "ASCII//TRANSLIT"))
  z <- gsub("([[:alpha:]])'\\s+", "\\1", z)  # join apostrophe prefixes
  trimws(gsub("[^[:alnum:]]+", " ", z))      # punctuation and hyphens -> space
}

# All output columns for distinct, non-empty cleaned names.
.parse_unique <- function(p, surname_first, particles) {
  np <- length(p)
  if (!np) {
    return(structure(rep(list(character()), length(.out_cols)), names = .out_cols))
  }
  parsed <- .parse_persons(p, surname_first, particles)
  res <- c(
    parsed[c("first", "last", "particle", "suffix")],
    .derive(parsed$given_tokens, parsed$given_groups, np),
    list(type = rep("person", np))
  )
  res$particle_initials <- .initials_of(gsub("'", "", res$particle, fixed = TRUE))
  res[names(.norm_map)] <- lapply(res[.norm_map], .normalize_name)

  # Complete normalized surname: particle + core when both are present.
  pn <- res$particle_norm
  ln <- res$last_core_norm
  has_p <- !is.na(pn) & nzchar(pn)
  has_l <- !is.na(ln) & nzchar(ln)
  res$last_norm <- ifelse(has_p, ifelse(has_l, paste(pn, ln), pn), ln)

  res[.out_cols]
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
parse_names <- function(x, surname_first = "auto", particles = .particles) {
  if (!is.character(x)) {
    stop("`x` must be a character vector.", call. = FALSE)
  }
  surname_first <- match.arg(surname_first, c("auto", "yes", "no"))

  # Clean and parse each distinct name once; NA and empty names keep NA rows.
  ux <- unique(x)
  cu <- .clean_names(ux)
  p <- unique(cu[!is.na(cu) & nzchar(cu)])
  idx <- match(cu, p)[match(x, ux)]

  res <- .parse_unique(p, surname_first, particles)
  out <- data.frame(original = x, lapply(res, `[`, idx), stringsAsFactors = FALSE)
  names(out$original) <- names(x)
  out
}
