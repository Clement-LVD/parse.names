#' Extract initials from name components
#'
#' Extract the first letter of each whitespace- or hyphen-separated component.
#'
#' @param x Character vector.
#' @return Character vector of initials separated by spaces.
#' @keywords internal
#' @examples
#' \dontrun{
#' .initials_of(c("Jean-Pierre", "Paul", "Jean François"))
#' }
.initials_of <- function(x) {
  x <- gsub("-", " ", x, fixed = TRUE)
  x <- gsub("(^|\\s)(\\S)\\S*", "\\1\\2", x, perl = TRUE)
  trimws(gsub("\\s+", " ", x))
}


#' Expand explicit initial tokens
#'
#' Convert tokens such as "JP" or "J-F" into space-separated initials.
#'
#' @param x Character vector of explicit initial tokens.
#' @return Character vector of expanded initials.
#' @keywords internal
#' @examples
#' \dontrun{
#' .expand_initials(c("JP", "J-F", "X"))
#' }
.expand_initials <- function(x) {
  toupper(gsub(
    "(.)(?=.)", "\\1 ",
    gsub("[^[:alpha:]]", "", x),
    perl = TRUE
  ))
}


#' Split values into one list element per input name
#'
#' @param x Vector or list of values.
#' @param grp Integer vector identifying the input name of each value.
#' @param np Number of input names.
#' @param empty Empty value to use for names without matching values.
#' @return List of length `np`.
#' @keywords internal
#' @examples
#' \dontrun{
#' .split_by_group(c("Jean", "Paul"), c(1L, 3L), 3L)
#' }
.split_by_group <- function(x, grp, np, empty = character()) {
  out <- rep(list(empty), np)

  if (length(x)) {
    z <- split(x, grp)
    out[as.integer(names(z))] <- unname(z)
  }

  out
}


#' Derive the first complete given name
#'
#' Select the first token not identified as an explicit initial.
#'
#' @param nodot Given-name tokens, with dots removed.
#' @param grp Input-name indices.
#' @param complete Indices of complete given-name tokens.
#' @param np Number of input names.
#' @return Character vector of length `np`.
#' @keywords internal
#' @examples
#' \dontrun{
#' p <- .parse_persons(c("Smith, Jean Paul", "Jones, J. P."))
#' .derive_first_name(
#'   p$given_tokens, p$given_groups,
#'   which(!p$given_initials), 2L
#' )
#' }
.derive_first_name <- function(nodot, grp, complete, np) {
  out <- rep(NA_character_, np)

  if (length(complete)) {
    i <- complete[!duplicated(grp[complete])]
    out[grp[i]] <- nodot[i]
  }

  out
}


#' Derive normalized complete given names
#'
#' @param nodot Given-name tokens, with dots removed.
#' @param grp Input-name indices.
#' @param complete Indices of complete given-name tokens.
#' @param np Number of input names.
#' @return List of normalized complete given names.
#' @keywords internal
#' @examples
#' \dontrun{
#' p <- .parse_persons("Smith, Jean-Pierre Paul")
#' .derive_first_names_norm(
#'   p$given_tokens, p$given_groups,
#'   which(!p$given_initials), 1L
#' )
#' }
.derive_first_names_norm <- function(nodot, grp, complete, np) {
  x <- .normalize_name(nodot[complete])
  .split_by_group(x, grp[complete], np)
}


#' Derive components of complete given names
#'
#' Split hyphenated given-name tokens while preserving their spelling.
#'
#' @param nodot Given-name tokens, with dots removed.
#' @param grp Input-name indices.
#' @param complete Indices of complete given-name tokens.
#' @param np Number of input names.
#' @return Nested list of complete given-name components.
#' @keywords internal
#' @examples
#' \dontrun{
#' p <- .parse_persons("Smith, Jean-François Paul")
#' .derive_first_names_components(
#'   p$given_tokens, p$given_groups,
#'   which(!p$given_initials), 1L
#' )
#' }
.derive_first_names_components <- function(nodot, grp, complete, np) {
  x <- strsplit(nodot[complete], "-", fixed = TRUE)
  .split_by_group(x, grp[complete], np, empty = list())
}


#' Derive given-name initials
#'
#' Use explicit initials when supplied and the first letter otherwise.
#'
#' @param first First character of each given-name token.
#' @param grp Input-name indices.
#' @param explicit Indices of explicit initial tokens.
#' @param expl Expanded explicit initials.
#' @param np Number of input names.
#' @return Character vector of initials, one string per input name.
#' @keywords internal
#' @examples
#' \dontrun{
#' p <- .parse_persons("Smith, Jean J-F")
#' e <- which(p$given_initials)
#' .derive_first_initials(
#'   substring(p$given_tokens, 1L, 1L),
#'   p$given_groups, e,
#'   .expand_initials(p$given_tokens[e]), 1L
#' )
#' }
.derive_first_initials <- function(first, grp, explicit, expl, np) {
  x <- first
  x[explicit] <- expl
  .collapse(x, grp, np)
}


#' Derive explicitly supplied initials
#'
#' @param grp Input-name indices.
#' @param explicit Indices of explicit initial tokens.
#' @param expl Expanded explicit initials.
#' @param np Number of input names.
#' @return Character vector of explicit initials.
#' @keywords internal
#' @examples
#' \dontrun{
#' p <- .parse_persons("Smith, J-F X.")
#' e <- which(p$given_initials)
#' .derive_first_initials_explicit(
#'   p$given_groups, e,
#'   .expand_initials(p$given_tokens[e]), 1L
#' )
#' }
.derive_first_initials_explicit <- function(grp, explicit, expl, np) {
  .collapse(expl, grp[explicit], np)
}


#' Derive explicit initial tokens
#'
#' Preserve the original boundaries of explicit initial tokens.
#'
#' @param nodot Given-name tokens, with dots removed.
#' @param grp Input-name indices.
#' @param explicit Indices of explicit initial tokens.
#' @param np Number of input names.
#' @return List of explicit initial tokens per input name.
#' @keywords internal
#' @examples
#' \dontrun{
#' p <- .parse_persons("Smith, J-F X.")
#' .derive_first_initials_explicit_tokens(
#'   p$given_tokens, p$given_groups,
#'   which(p$given_initials), 1L
#' )
#' }
.derive_first_initials_explicit_tokens <- function(nodot, grp, explicit, np) {
  .split_by_group(nodot[explicit], grp[explicit], np)
}


#' Derive initials from complete given names
#'
#' @param first First character of each given-name token.
#' @param grp Input-name indices.
#' @param complete Indices of complete given-name tokens.
#' @param np Number of input names.
#' @return Character vector of derived initials.
#' @keywords internal
#' @examples
#' \dontrun{
#' p <- .parse_persons("Smith, Jean-Pierre Paul")
#' .derive_first_initials_derived(
#'   substring(p$given_tokens, 1L, 1L),
#'   p$given_groups, which(!p$given_initials), 1L
#' )
#' }
.derive_first_initials_derived <- function(first, grp, complete, np) {
  .collapse(first[complete], grp[complete], np)
}


#' Derive complete given-name initials
#'
#' Expand hyphenated complete given names into their component initials.
#'
#' @param nodot Given-name tokens, with dots removed.
#' @param first First character of each given-name token.
#' @param grp Input-name indices.
#' @param explicit Indices of explicit initial tokens.
#' @param complete Indices of complete given-name tokens.
#' @param expl Expanded explicit initials.
#' @param np Number of input names.
#' @return Character vector of complete initials.
#' @keywords internal
#' @examples
#' \dontrun{
#' p <- .parse_persons("Smith, Jean-Pierre J-F")
#' e <- which(p$given_initials)
#' c <- which(!p$given_initials)
#' .derive_complete_initials(
#'   p$given_tokens, substring(p$given_tokens, 1L, 1L),
#'   p$given_groups, e, c,
#'   .expand_initials(p$given_tokens[e]), 1L
#' )
#' }
.derive_complete_initials <- function(
  nodot, first, grp, explicit, complete, expl, np
) {
  x <- first
  x[explicit] <- expl
  x[complete] <- .initials_of(nodot[complete])
  .collapse(x, grp, np)
}

#' Extract compound given names
#'
#' @param nodot Given-name tokens.
#' @param grp Input-name indices.
#' @param complete Indices of complete given-name tokens.
#' @param np Number of input names.
#' @return Nested list of compound given names.
#' @keywords internal
.compound_names <- function(nodot, grp, complete, np) {
  x <- strsplit(nodot[complete], "-", fixed = TRUE)
  keep <- lengths(x) > 1L
  .split_by_group(x[keep], grp[complete][keep], np, empty = list())
}

#' Derive given-name fields
#'
#' Coordinate the derivation of given-name columns from parsed tokens.
#'
#' @param nodot Given-name tokens, with dots removed.
#' @param grp Input-name indices.
#' @param ini Logical vector identifying explicit initial tokens.
#' @param np Number of input names.
#' @return Named list of derived given-name columns.
#' @keywords internal
#' @examples
#' \dontrun{
#' p <- .parse_persons(c("Smith, Jean-François Paul", "Jones, J-F X."))
#' .derive(p$given_tokens, p$given_groups, p$given_initials, 2L)
#' }
.derive <- function(nodot, grp, ini = .looks_like_initials(nodot), np) {
  explicit <- which(ini)
  complete <- which(!ini)

  first <- substring(nodot, 1L, 1L)
  expl <- .expand_initials(nodot[explicit])

  list(
    first_name = .derive_first_name(nodot, grp, complete, np),
    first_names_norm = .derive_first_names_norm(nodot, grp, complete, np),
    first_names_components =
      .derive_first_names_components(nodot, grp, complete, np),
    compound_names = .compound_names(nodot, grp, complete, np),
    first_initials =
      .derive_first_initials(first, grp, explicit, expl, np),
    first_initials_explicit =
      .derive_first_initials_explicit(grp, explicit, expl, np),
    first_initials_explicit_tokens =
      .derive_first_initials_explicit_tokens(nodot, grp, explicit, np),
    first_initials_derived =
      .derive_first_initials_derived(first, grp, complete, np),
    complete_initials =
      .derive_complete_initials(
        nodot, first, grp, explicit, complete, expl, np
      )
  )
}