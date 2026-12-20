
.normalize_name_legacy <- function(x) {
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
