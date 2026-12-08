# First letter of every word / hyphen component: "Jean-Pierre" -> "J P".
.initials_of <- function(x) {
  x <- gsub("(^|\\s)(\\S)\\S*", "\\1\\2", gsub("-", " ", x, fixed = TRUE), perl = TRUE)
  trimws(gsub("\\s+", " ", x))
}

# First names and initials from the given-name tokens (grp = name index).
.derive <- function(nodot, grp, np) {
  ini <- .looks_like_initials(nodot)
  expl <- gsub("(.)(?=.)", "\\1 ", gsub("[^[:alpha:]]", "", nodot), perl = TRUE) # "JP" -> "J P"
  one <- substring(nodot, 1L, 1L)                                               # one initial per token
  pick <- function(x, sel) .collapse(x[sel], grp[sel], np)
  every <- !logical(length(nodot))

  first_name <- rep(NA_character_, np)
  i <- which(!ini)
  i <- i[!duplicated(grp[i])]
  first_name[grp[i]] <- nodot[i]

  list(
    first_name = first_name,
    first_initials = pick(ifelse(ini, expl, one), every),
    first_initials_explicit = pick(expl, ini),
    first_initials_derived = pick(one, !ini),
    complete_initials = pick(ifelse(ini, expl, .initials_of(nodot)), every)
  )
}
