#' Clean bibliographic author names
#'
#' Apply conservative text cleaning to bibliographic author names
#' before parsing. The function standardizes whitespace, typographic
#' dashes and apostrophes, and removes parenthetical content.
#'
#' Original capitalization, accents and meaningful punctuation are
#' preserved. Missing values remain `NA_character_`.
#'
#' This function only cleans text. It does not interpret name
#' components, identify surname particles or attempt to resolve
#' ambiguous name structures.
#'
#' @param x A character vector of author names.
#'
#' @return A character vector with the same length and names as `x`.
#'   Missing values remain `NA_character_`.
#'
#' @details
#' The following transformations are applied:
#'
#' - Unicode whitespace characters are converted to ordinary spaces.
#' - Consecutive whitespace is collapsed into a single space.
#' - Leading and trailing whitespace is removed.
#' - Unicode dash characters (U+2010 to U+2015) are converted
#'   to standard hyphens.
#' - Typographic apostrophes are converted to straight apostrophes.
#' - Parenthetical content is removed, including nested parentheses.
#' - Whitespace immediately before commas, periods, semicolons
#'   and colons is removed.
#'
#' Unbalanced parentheses are preserved. Other punctuation,
#' capitalization and accents are left unchanged.
#'
#' @seealso [parse_names()] for parsing cleaned names into name
#'   components.
#'
#' @examples
#' names <- c(
#'   "  Van   Der Berg, Jan  ",
#'   "O\u2019Connor, Patrick",
#'   "Smith\u2014Jones, John",
#'   "Saqr, Mohammed (ORCID: 0000-0000)"
#' )
#'
#' clean_names(names)
#'
#' clean_names(c("J.P. Smith", "D'Arcy", NA_character_))
#'
#' @export
clean_names <- function(x) {
  if (!is.character(x)) {
    stop("`x` must be a character vector.", call. = FALSE)
  }
  # gsub() and trimws() pass NA through; out[] <- keeps names.
  regexx <- "[\u00A0\u1680\u2000-\u200A\u202F\u205F\u3000]"
  z <- gsub(regexx, " ", x, perl = TRUE)
  z <- gsub("[\u2010-\u2015]", "-", z, perl = TRUE)
  z <- gsub("[\u2018-\u201B\u02BC\uFF07]", "'", z, perl = TRUE)
  z <- gsub("([[:alpha:]])'\\s+", "\\1", z, perl = TRUE) # suppress space before a strophe (e.g., O' Connor => O'Connor)

  repeat {  # nested parentheses: strip innermost groups until stable
    cleaned <- gsub("\\s*\\([^()]*\\)", " ", z, perl = TRUE)
    if (identical(cleaned, z)) break
    z <- cleaned
  }
  z <- gsub("[[:space:]]+([,.;:])", "\\1", z, perl = TRUE)
  z <- trimws(gsub("[[:space:]]+", " ", z, perl = TRUE))
  x[] <- z
  x
}


# desaccentuation
.normalize_first_name_resolve <- function(x) {

  x <- iconv(x, from = "", to = "ASCII//TRANSLIT")
  x <- tolower(x) #lower va trop loin : on a besoin des majuscules plus tard! 
  # x <- gsub("([[:alpha:]])'\\s+", "\\1", x, perl = TRUE) #xxx supprimer l'espace avant une apostrophe = envoye avant
  x <- gsub("-", " ", x, fixed = TRUE) # LES TIRETS SONT NORMALISES EN ESPACE : on perd les prenoms composes ici
  x <- gsub("[^[:alnum:]]+", " ", x)
  return(x)
  # trimws(gsub("[[:space:]]+", " ", x)) #on a deja fait avec le helper d'avant
}
