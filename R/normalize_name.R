
#' Normalize name components
#'
#' Normalize name components for comparison by transliterating accents,
#' applying Unicode case folding, and standardizing apostrophes, separators,
#' punctuation, and whitespace.
#'
#' Missing values are preserved.
#'
#' @param x A character vector.
#' @importFrom stringi stri_trans_general stri_trans_casefold
#' @return A character vector of normalized components.
#'
#' @keywords internal
.normalize_name <- function(x) {
  # ICU builds a transliterator per call: transliterate each distinct value once.
  u <- unique(x[!is.na(x)])
  z <- stringi::stri_trans_casefold(stringi::stri_trans_general(u, "Latin-ASCII"))

  # Join apostrophe prefixes to the following name component.
  z <- gsub("([[:alpha:]])'\\s+", "\\1", z)

  # Normalize separators and punctuation.
  z <- gsub("[-]", " ", z)
  z <- gsub("[^[:alnum:]]+", " ", z)
  z <- trimws(gsub("[[:space:]]+", " ", z))

  z[match(x, u)]
}
