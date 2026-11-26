
#' Clean bibliographic author names
#'
#' Performs conservative text cleaning on author names before parsing.
#' The function standardizes whitespace, typographic dashes and
#' apostrophes, and removes parenthetical content.
#'
#' Original capitalization, accents and meaningful punctuation are
#' preserved. Missing values remain `NA_character_`.
#'
#' Processing is vectorized and does not attempt to interpret name
#' components or identify personal name particles.
#'
#' @param x A character vector of author names.
#'
#' @return A character vector with the same length and names as `x`.
#'
#' @details
#' The following transformations are applied:
#' \itemize{
#'   \item Unicode whitespace is converted to ordinary spaces.
#'   \item Consecutive whitespace is collapsed into a single space.
#'   \item Leading and trailing whitespace is removed.
#'   \item Unicode dash characters are converted to hyphens.
#'   \item Typographic apostrophes are converted to straight apostrophes.
#'   \item Parenthetical content is removed, including nested parentheses.
#' }
#'
#' Punctuation such as commas, periods, hyphens and apostrophes is
#' otherwise preserved.
#'
#' @examples
#' names <- c(
#'   "  Van   Der Berg, Jan  ",
#'   "O\u2019Connor, Patrick",
#'   "Smith\u2014Jones, John",
#'   "Saqr, Mohammed (ORCID: 0000-0000)"
#' )
#'
#' .clean_names(names)
#'
#' .clean_names(c("J.P. Smith", "D'Arcy", NA_character_))
#'
#' @export
.clean_names <- function(x) {

  if (!is.character(x)) {
    stop(
      "`x` must be a character vector.",
      call. = FALSE
    )
  }

  if (!length(x)) {
    return(x)
  }

  out <- x
  valid <- !is.na(out)

  if (!any(valid)) {
    return(out)
  }

  z <- out[valid]

  # Normalize Unicode whitespace.
  z <- gsub(
    "[\u00A0\u1680\u2000-\u200A\u202F\u205F\u3000]",
    " ",
    z,
    perl = TRUE
  )

  # Normalize typographic dashes.
  z <- gsub(
    "[\u2010-\u2015]",
    "-",
    z,
    perl = TRUE
  )

  # Normalize typographic apostrophes.
  z <- gsub(
    "[\u2018-\u201B\u02BC\uFF07]",
    "'",
    z,
    perl = TRUE
  )

  # Remove parenthetical content, including nested parentheses.
  # Repeat until no more balanced groups can be removed.
  repeat {

    cleaned <- gsub(
      "\\s*\\([^()]*\\)",
      " ",
      z,
      perl = TRUE
    )

    if (identical(cleaned, z)) {
      break
    }

    z <- cleaned
  }
  # Remove whitespace immediately before punctuation.
  z <- gsub(
    "[[:space:]]+([,.;:])",
    "\\1",
    z,
    perl = TRUE
  )
  # Collapse whitespace and trim.
  z <- gsub(
    "[[:space:]]+",
    " ",
    z,
    perl = TRUE
  )

  z <- trimws(z)

  out[valid] <- z

  out
}
