#' Initials of each space- or hyphen-separated part
#' @noRd
.initials_of <- function(x) {
  x <- gsub("-", " ", x, fixed = TRUE)
  x <- gsub("(^|\\s)(\\S)\\S*", "\\1\\2", x, perl = TRUE)
  trimws(gsub("\\s+", " ", x))
}

#' Derive given-name fields from given-name tokens
#'
#' @param nodot Given-name tokens without dots.
#' @param grp Name index of each token (contiguous, ascending).
#' @param ini Is each token made of explicit initials?
#' @param np Number of names.
#' @noRd
.derive <- function(nodot, grp, ini = .looks_like_initials(nodot), np) {
  full <- !ini
  # One list element per name, from the tokens (or token parts) in `x`.
  by_name <- function(x, keep, empty = character()) {
    out <- rep(list(empty), np)
    z <- split(x, grp[keep])
    out[as.integer(names(z))] <- unname(z)
    out
  }

  first <- toupper(substring(nodot, 1L, 1L))
  # "JP" -> "J P" for explicit initials; other tokens give their first letter.
  initials <- first
  initials[ini] <- toupper(gsub("(.)(?=.)", "\\1 ",
  gsub("[^[:alpha:]]", "", nodot[ini]), perl = TRUE))
  # Same, but complete hyphenated names give one initial per part.
  complete <- initials
  complete[full] <- .initials_of(nodot[full])

  parts <- strsplit(nodot[full], "-", fixed = TRUE)
  parts_norm <- .split_owner_resolve(.normalize_name(unlist(parts)),
                                     rep(seq_along(parts), lengths(parts)), length(parts))
  compound <- lengths(parts) > 1L

  list(
    first_name = nodot[full][match(seq_len(np), grp[full])],
    first_names_norm = by_name(.normalize_name(nodot[full]), full),
    first_names_components = by_name(parts, full, list()),
    first_names_components_norm = by_name(parts_norm, full, list()),
    compound_names = by_name(parts[compound], which(full)[compound], list()),
    compound_names_norm = by_name(parts_norm[compound], which(full)[compound], list()),
    initials = .collapse(initials, grp, np),
    first_initials_explicit = .collapse(initials[ini], grp[ini], np),
    first_initials_explicit_tokens = by_name(nodot[ini], ini),
    first_initials_derived = .collapse(first[full], grp[full], np),
    complete_initials = .collapse(complete, grp, np)
  )
}
