# Output columns, in order (after `original`).
.out_cols <- c(
  "first", "last", "last_core", "particle", "suffix", "parse_scenario",
  "first_name", "first_names_norm", "first_names_components", "first_names_components_norm",
  "compound_names", "compound_names_norm",
   "initials", "complete_initials",
  "first_initials_explicit","first_initials_explicit_tokens", "first_initials_derived",
  "first_initials_explicit_norm", "first_initials_derived_norm",
  "particle_initials", "first_norm", "initials_norm",
  "complete_initials_norm", "particle_initials_norm",
  "last_norm", "last_core_norm", "particle_norm"
)

# Normalized column <- raw column it is computed from.
.norm_cols <- c(
  "first",
  "initials",
  "complete_initials",
  "first_initials_explicit",
  "first_initials_derived",
  "particle_initials",
  "last",
  "last_core",
  "particle"
)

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
#' Recognized surname particles are extracted separately and
#' included in the complete surname representation.
#'
#' For example, `"Van der Berg"` is represented as:
#' - `last = "Van der Berg"`
#' - `last_core = "Berg"`
#' - `particle = "Van der"`
#'
#' In given-first names, a recognized particle following the
#' initial given-name token can mark the beginning of the surname.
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
#' The parser distinguishes initials explicitly present in the input
#' from those derived from complete given names.
#'
#' `initials` contains one initial per given-name token.
#' For hyphenated given names, it retains only the initial of the
#' complete token. `complete_initials` instead includes one initial
#' for each hyphen-separated component.
#'
#' For example, `"Jean-Pierre René"` produces:
#' - `initials = "J R"`
#' - `complete_initials = "J P R"`
#' - `first_initials_derived = "J R"`
#'
#' Explicit initials are returned separately in
#' `first_initials_explicit`. Their original tokens are retained
#' in `first_initials_explicit_tokens`.
#'
#' \strong{Normalization}
#'
#' Normalized columns are generated from their corresponding
#' character columns by appending the `_norm` suffix.
#'
#' Normalization converts text to ASCII, applies Unicode case
#' folding, and standardizes punctuation, separators and whitespace.
#' It is designed to provide consistent values for name comparison,
#' without replacing the original parsed components.
#'
#' List-columns containing normalized given names or components
#' are normalized element by element while preserving their
#' nested structure.
#'
#' @return A data frame with one row per input name, containing:
#'
#' \strong{Original input}
#'
#' - `original`: original input string, preserved unchanged.
#'
#' \strong{Parsed name components}
#'
#' - `first`: given-name part of the name, including explicit initials
#'   when present.
#' - `last`: complete surname, including any recognized surname particle.
#' - `last_core`: surname without its recognized particle.
#' - `particle`: recognized surname particle, extracted separately
#'   from `last`.
#' - `suffix`: recognized name suffix, such as `"Jr"`, `"Sr"` or `"III"`.
#' - `parse_scenario`: parsing strategy used to interpret the name.
#'
#' \strong{Given-name information}
#'
#' - `first_name`: first complete given name, excluding explicit
#'   initials. Missing when no complete given name is identified.
#' - `first_names_norm`: normalized complete given names, stored
#'   as a list-column with one element per given name.
#' - `first_names_components`: complete given names split into
#'   hyphen-separated components, stored as a nested list-column.
#' - `first_names_components_norm`: normalized versions of these
#'   hyphen-separated components, with the same nested structure.
#' - `compound_names`: complete given names containing hyphens,
#'   stored as a list-column.
#' - `compound_names_norm`: normalized versions of compound given
#'   names, stored as a list-column.
#'
#' \strong{Initials}
#'
#' - `initials`: one initial per given-name token. Explicit
#'   multi-letter initials are split into individual letters.
#' - `complete_initials`: one initial per given-name component,
#'   including all components of hyphenated given names.
#' - `first_initials_explicit`: initials explicitly provided in
#'   the input, flattened into a space-separated character string.
#' - `first_initials_explicit_tokens`: original tokens identified
#'   as explicit initials, stored as a list-column.
#' - `first_initials_derived`: initials derived from complete
#'   given names, with one initial per given-name token.
#' - `particle_initials`: initials derived from the recognized
#'   surname particle.
#'
#' \strong{Normalized fields}
#'
#' For each scalar character field listed below, the corresponding
#' `_norm` column contains its normalized representation:
#'
#' - `first_norm`: normalized `first`.
#' - `last_norm`: normalized `last`, including recognized particles.
#' - `last_core_norm`: normalized `last_core`, excluding particles.
#' - `particle_norm`: normalized `particle`.
#' - `initials_norm`: normalized `initials`.
#' - `complete_initials_norm`: normalized `complete_initials`.
#' - `first_initials_explicit_norm`: normalized
#'   `first_initials_explicit`.
#' - `first_initials_derived_norm`: normalized
#'   `first_initials_derived`.
#' - `particle_initials_norm`: normalized `particle_initials`.
#'
#' Normalization converts characters to ASCII, applies Unicode
#' case folding, and standardizes punctuation, separators and
#' whitespace. It is intended for comparison and matching rather
#' than display. Missing values are preserved.
#'
#' The list-columns `first_names_norm`, `first_names_components_norm`
#' and `compound_names_norm` contain normalized given-name
#' components directly; they do not have additional `_norm` columns.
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
  # With nothing to parse, a dummy name yields correctly typed columns.
  if (!length(p)) p <- "x"

  parsed <- .parse_persons(p, surname_first, particles)
  
 res <- c(parsed[c("first", "last", "last_core", "particle", "suffix", "parse_scenario")],
  .derive(parsed$given_tokens, parsed$given_groups, parsed$given_initials, length(p)))

  res$particle_initials <- .initials_of(gsub("'", "", res$particle, fixed = TRUE))
  #creating normalized version of several cols :
  res[paste0(.norm_cols, "_norm")] <- lapply(res[.norm_cols], .normalize_name)

  # Restore the input order; NA rows get empty vectors in list-columns.
  records <- lapply(res[.out_cols], `[`, idx)
  for (nm in .out_cols[vapply(records, is.list, logical(1))]) {
    vec <- nm %in% c("first_names_norm", "first_initials_explicit_tokens")
    records[[nm]][is.na(idx)] <- list(if (vec) character() else list())
    records[[nm]] <- I(records[[nm]])
  }

  out <- data.frame(original = x, records, stringsAsFactors = FALSE)
  names(out$original) <- names(x)
  out
}
