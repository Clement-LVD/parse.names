
# Identify consecutive TRUE values at the beginning of each group.
.lead_run <- function(flag, grp) {

  if (!length(flag)) {
    return(logical(0))
  }

  not_flag <- !flag
  cs <- cumsum(not_flag)

  first <- !duplicated(grp)
  group_index <- cumsum(first)

  base <- (cs - not_flag)[first]

  flag & (cs - base[group_index]) == 0L
}


# Identify consecutive TRUE values at the end of each group.
.trail_run <- function(flag, grp) {

  rev(.lead_run(rev(flag), rev(grp)))
}


# Detect tokens consisting of one to three uppercase letters.
.looks_like_initials <- function(x) {

  out <- rep(FALSE, length(x))

  valid <- !is.na(x)

  if (!any(valid)) {
    return(out)
  }

  z <- x[valid]

   out[valid] <- grepl(
    "^[[:upper:]]{1,3}\\.?$|^[[:upper:]](?:[.-][[:upper:]]){1,2}\\.?$",
    z,
    perl = TRUE
  )

  out
}


# Identify surname particles.

.is_particle <- function(tok, particles, mode = "both") {

  listed <- tolower(tok) %in% particles
  lowercase <- grepl("^[[:lower:]]", tok)
  apostrophe_prefix <- grepl("^[[:alpha:]]'$", tok)

  switch(
    mode,
    list = listed | apostrophe_prefix,
    lowercase = lowercase | apostrophe_prefix,
    both = listed | lowercase | apostrophe_prefix
  )
}


# Collapse selected tokens into one string per group.
.collapse <- function(x, grp, mask, np) {

  out <- rep(NA_character_, np)

  if (!any(mask)) {
    return(out)
  }

  groups <- split(
    x[mask],
    factor(grp[mask], levels = seq_len(np))
  )

  has_values <- lengths(groups) > 0L

  out[has_values] <- vapply(
    groups[has_values],
    paste,
    character(1),
    collapse = " "
  )

  out
}
