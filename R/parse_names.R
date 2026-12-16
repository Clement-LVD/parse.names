# Output columns, in order (after `original`).
.out_cols <- c(
  "first", "last", "particle", "suffix", "parse_scenario",
  "first_name", "first_names_norm", "first_names_components","compound_names", "compound_names_norm",
   "first_initials", "complete_initials",
  "first_initials_explicit","first_initials_explicit_tokens", "first_initials_derived",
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
#.normalize_name <- function(x) {
#  z <- tolower(iconv(x, from = "", to = "ASCII//TRANSLIT"))
#  z <- gsub("([[:alpha:]])'\\s+", "\\1", z)  # join apostrophe prefixes
#  trimws(gsub("[^[:alnum:]]+", " ", z))      # punctuation and hyphens -> space}

# All output columns for distinct, non-empty cleaned names.
.parse_unique <- function(p, surname_first, particles) {
  np <- length(p)

  if (!np) {
    list_cols <- c(
  "first_names_norm",
  "first_names_components",
  "compound_names",
  "compound_names_norm",
  "first_initials_explicit_tokens"
)

    out <- vector("list", length(.out_cols))
    names(out) <- .out_cols

    for (nm in .out_cols) {
      out[[nm]] <- if (nm %in% list_cols) list() else character()
    }

    return(out)
  }

  parsed <- .parse_persons(p, surname_first, particles)

  res <- c(
    parsed[c("first", "last", "particle", "suffix", "parse_scenario")],
    .derive(parsed$given_tokens, parsed$given_groups,  parsed$given_initials, np)
  )

  res$particle_initials <- .initials_of(gsub(
    "'", "", res$particle, fixed = TRUE
  ))

  res[names(.norm_map)] <- lapply(res[.norm_map], .normalize_name)

  res$compound_names_norm <- lapply(res$compound_names, function(x) lapply(x, .normalize_name) 
)

  # Complete normalized surname: particle + core when both are present.
  pn <- res$particle_norm
  ln <- res$last_core_norm
  has_p <- !is.na(pn) & nzchar(pn)
  has_l <- !is.na(ln) & nzchar(ln)

  res$last_norm <- ifelse(
    has_p,
    ifelse(has_l, paste(pn, ln), pn),
    ln
  )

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
#'     \item{"always"}{Treats plain names as surname-first.}
#'     \item{"never"}{Treats plain names as given-first.}
#'   }
#'   Names containing commas are always interpreted as
#'   surname-first.
#'
#' @param particles Character vector of recognized surname
#'   particles. These are used when identifying particle
#'   components in surnames.
#'
#' @return A data frame with one row per input name. It contains the
#'   original input, parsed name components, initials and normalized
#'   representations.
#'
#'   **Original and parsed components**
#'
#'   - `original`: Original input string, unchanged.
#'   - `first`: Parsed given-name string, including explicit initials
#'     when present.
#'   - `last`: Surname core, excluding any separately identified
#'     particle.
#'   - `particle`: Recognized surname particle or apostrophe prefix,
#'     when present.
#'   - `suffix`: Recognized name suffix, standardized to forms such
#'     as `Jr`, `Sr`, `II`, `III` or `IV`.
#'
#'   **Given names and initials**
#'
#'   - `first_name`: First complete given name found. Missing when
#'     no complete given name is available.
#'   - `first_initials`: Given-name initials, with one initial per
#'     token. Explicit initials are preserved; complete given names
#'     contribute their first letter.
#'   - `first_initials_explicit`: Initials explicitly present in
#'     the input.
#'   - `first_initials_derived`: Initials derived from complete
#'     given-name tokens, with one initial per token.
#'   - `complete_initials`: All given-name initials, expanding
#'     complete hyphenated or multi-component given names into
#'     their individual initials. Explicit initials are preserved.
#'
#'   **Particle initials**
#'
#'   - `particle_initials`: Initials derived from the recognized
#'     surname particles.
#'
#'   **Normalized fields**
#'
#'   These fields provide normalized representations intended
#'   for comparison and matching. They are not replacements for
#'   the original or parsed name components.
#'
#'   - `first_norm`: Normalized given-name string.
#'   - `initials_norm`: Normalized form of `first_initials`.
#'   - `complete_initials_norm`: Normalized form of
#'     `complete_initials`.
#'   - `first_initials_explicit_norm`: Normalized form of
#'     `first_initials_explicit`.
#'   - `first_initials_derived_norm`: Normalized form of
#'     `first_initials_derived`.
#'   - `particle_initials_norm`: Normalized form of
#'     `particle_initials`.
#'   - `last_norm`: Normalized complete surname, including the
#'     particle when present.
#'   - `last_core_norm`: Normalized surname core, excluding
#'     recognized particles and apostrophe prefixes.
#'   - `particle_norm`: Normalized surname particle.
#'
#'   Missing and empty input values produce rows whose parsed
#'   fields are `NA`.
#'
#' @param x A character vector of bibliographic personal names.
#'   Missing and empty values are retained in the output but are
#'   not parsed. Input order and names are preserved.
#'
#' @param surname_first How to interpret names without commas.
#'   One of:
#'   * `"auto"`: automatically detects surname-first forms from
#'     final initials or a leading surname particle. Otherwise,
#'     uses given-first order.
#'   * `"always"`: forces surname-first interpretation.
#'   * `"never"`: forces given-first interpretation.
#'
#'   Names containing commas are always interpreted as
#'   surname-first, independently of this argument.
#'
#' @param particles A character vector of recognized surname
#'   particles. The default is the package's internal
#'   `.particles` vector. Particle recognition is case-insensitive.
#'   Custom values replace the default vector.
#'
#' @details
#' \strong{Name order}
#'
#' Comma-separated names are interpreted as surname-first:
#' the part before the first comma is the surname field, and
#' the part after the comma is the given-name field.
#'
#' For names without commas, `surname_first = "auto"` uses
#' two structural clues to detect surname-first order:
#' * A final sequence of initials, as in `"Smith J P"`.
#' * A leading recognized surname particle, as in
#'   `"Van der Berg John"`.
#'
#' If neither clue is present, the name is interpreted as
#' given-first.
#'
#' \strong{Surname particles}
#'
#' Recognized particles are extracted from the beginning of
#' the surname. They are returned separately from the surname
#' core. In given-first names, a recognized particle following
#' the initial given-name token can mark the beginning of the
#' surname.
#'
#' Lowercase tokens are also considered potential particles.
#' Consequently, some given names may be mistaken for particles.
#'
#' \strong{Suffixes}
#'
#' Recognized suffixes are removed before the remaining name
#' is parsed. They may occur at the end of either field in
#' comma-separated names. Recognized suffixes include `Jr`,
#' `Sr`, `II`, `III` and `IV`, with ordinal aliases where
#' applicable.
#'
#' \strong{Initials}
#'
#' Explicit initials are distinguished from initials derived
#' from complete given names. Hyphenated given names may
#' contribute more than one initial to `complete_initials`.
#'
#' \strong{Normalization}
#'
#' Normalized fields are generated by converting characters
#' to ASCII, changing case, and standardizing punctuation,
#' separators and whitespace. They are intended for comparison
#' and matching, not as replacements for the original values.
#'
#' @return A data frame with one row per input name, containing:
#'
#' - `original`: original input string.
#'
#' - `first`, `last`, `particle`, `suffix`: parsed name components.
#'   `first` contains the given-name part, `last` the surname core,
#'   and `particle` any recognized leading surname particle.
#'
#' - `parse_scenario`: parsing strategy used for the name.
#'
#' - `first_name`: first given-name token identified as a complete name.
#'
#' - `first_initials`: one initial per given-name token.
#'
#' - `complete_initials`: initials including all components of
#'   hyphenated given names.
#'
#' - `first_initials_explicit`: initials explicitly present in the input.
#'
#' - `first_initials_derived`: initials derived from complete given names.
#'
#' - `particle_initials`: initials of the surname particle.
#'
#' - `first_norm`, `initials_norm`, `complete_initials_norm`,
#'   `first_initials_explicit_norm`, `first_initials_derived_norm`:
#'   normalized versions of the corresponding given-name fields.
#' 
#' - `first_names_norm`: normalized complete given-name tokens,
#'   stored as a list-column.
#' 
#' - `first_names_components`: original complete given names split
#'   into their hyphen-separated components, stored as a nested
#'   list-column. Case and accents are preserved.
#'
#' - `last_norm`, `last_core_norm`, `particle_norm`:
#'   normalized surname fields. `last_norm` combines the particle
#'   and surname core when both are present.
#'
#' Normalized fields are lowercase ASCII representations with
#' punctuation and separators standardized.
#'
#' @section Parsing scenarios:
#' The `parse_scenario` column records the strategy used:
#' * `"comma"`: comma-separated surname-first format.
#' * `"given_first"`: given-first interpretation.
#' * `"surname_first_initials"`: surname-first detected from
#'   final initials.
#' * `"surname_first_particle"`: surname-first detected from
#'   a leading particle.
#' * `"surname_first_forced"`: surname-first imposed by
#'   `surname_first = "always"`.
#' @section Recognized surname particles:
#' The default particle list includes:
#' @eval paste0("`", paste(.particles, collapse = "`, `"), "`.")
#'
#' @examples
#' x <- c(
#'   "Smith, John A.",
#'   "O'Connor, Patrick",
#'   "de la Fontaine, Jean-Pierre",
#'   "Van der Berg John",
#'   "Van der Berg J, II",
#'   "WANG Y"
#' )
#'
#' parsed <- parse_names(x)
#' parsed[c("original", "first", "particle", "last", "suffix")]
#'
#' # Force surname-first interpretation without commas.
#' parse_names("Wang John", surname_first = "always")
#'
#' # Preserve missing and empty entries.
#' parse_names(c("Smith, John", NA_character_, ""))
#'
#' @export
parse_names <- function(x, surname_first = "auto", particles = .particles) {
  if (!is.character(x)) {
    stop("`x` must be a character vector.", call. = FALSE)
  }
  surname_first <- match.arg(surname_first, c("auto", "always", "never"))

  # Clean and parse each distinct name once; NA and empty names keep NA rows.
  ux <- unique(x)
  cu <- clean_names(ux)
  p <- unique(cu[!is.na(cu) & nzchar(cu)])
  idx <- match(cu, p)[match(x, ux)]

  res <- .parse_unique(p, surname_first, particles)
  records <- lapply(res, `[`, idx)

# Preserve list-columns for complete given names and other cols, when restoring the original input order.
  list_cols <- c(
    "first_names_norm",
    "first_names_components",
    "first_initials_explicit_tokens", "compound_names", "compound_names_norm")

  for (nm in list_cols) {
    empty <- if (nm %in% c( "first_names_components",
  "compound_names",   "compound_names_norm" )) list() else character()

    records[[nm]] <- I(lapply(idx, function(i) {
      if (is.na(i)) empty else res[[nm]][[i]]
    }))
  }

  out <- data.frame(original = x, records, stringsAsFactors = FALSE)
  names(out$original) <- names(x)
  out 
}
