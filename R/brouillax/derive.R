# First letter of every word / hyphen component: "Jean-Pierre" -> "J P".
.initials_of <- function(x) {

  x <- gsub("(^|\\s)(\\S)\\S*", "\\1\\2",
            gsub("-", " ", x, fixed = TRUE), perl = TRUE)
  trimws(gsub("\\s+", " ", x))
}

#refactoring : specific helpers
# Preserve explicit initial tokens, including hyphenated initials.
.explicit_initial_tokens <- function(nodot, grp, np) {
  out <- rep(list(character()), np)

  ini <- .looks_like_initials(nodot)
  i <- which(ini)

  if (length(i)) {
    by_name <- split(nodot[i], grp[i])
    out[as.integer(names(by_name))] <- unname(by_name)
  }

  out
}

# First names and initials from the given-name tokens (grp = name index).
.derive <- function(nodot, grp, np) {
  ini <- .looks_like_initials(nodot)
  expl <- gsub("(.)(?=.)", "\\1 ",
    gsub("[^[:alpha:]]", "", nodot), perl = TRUE)
  one <- substring(nodot, 1L, 1L)
  pick <- function(x, sel) .collapse(x[sel], grp[sel], np)
  every <- !logical(length(nodot))

  first_name <- rep(NA_character_, np)
  i <- which(!ini)
  i <- i[!duplicated(grp[i])]
  first_name[grp[i]] <- nodot[i]

  # Collect all complete given names, excluding explicit initials.
  first_names_norm <- rep(list(character()), np)
  i <- which(!ini)

  if (length(i)) {
    by_name <- split(.normalize_name(nodot[i]), grp[i])
    first_names_norm[as.integer(names(by_name))] <- unname(by_name)
  }

  list(
    first_name = first_name,
    first_names_norm = first_names_norm,
    first_initials = pick(ifelse(ini, expl, one), every),
    first_initials_explicit = pick(expl, ini),
    first_initials_explicit_tokens =
      .explicit_initial_tokens(nodot, grp, np),
    first_initials_derived = pick(one, !ini),
    complete_initials = pick(ifelse(ini, expl, .initials_of(nodot)), every)
  )
}