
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
  valid <- !is.na(x)
  out <- rep(NA_character_, length(x))

  if (!any(valid)) {
    return(out)
  }

  z <- stringi::stri_trans_general(x[valid], "Latin-ASCII")
  z <- stringi::stri_trans_casefold(z)

  # Join apostrophe prefixes to the following name component.
  z <- gsub("([[:alpha:]])'\\s+", "\\1", z)

  # Normalize separators and punctuation.
  z <- gsub("[-]", " ", z)
  z <- gsub("[^[:alnum:]]+", " ", z)
  z <- trimws(gsub("[[:space:]]+", " ", z))

  out[valid] <- z
  out
}