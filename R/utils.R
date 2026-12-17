# Cumulative sum restarted at each group (groups must be contiguous).
.grp_cumsum <- function(x, grp) {
  cs <- cumsum(x)
  start <- !duplicated(grp)
  cs - (cs - x)[start][cumsum(start)]
}

# TRUE for the consecutive TRUE values at the start / end of each group.
.lead_run  <- function(flag, grp) flag & .grp_cumsum(!flag, grp) == 0L
.trail_run <- function(flag, grp) rev(.lead_run(rev(flag), rev(grp)))

# Tokens made of explicit initials ("J", "J.", "JP", "J.-P.").
.looks_like_initials <- function(x) {
  regexx1 <- "^[[:upper:]]\\.?$|^[[:upper:]]{2}$"
  regexx2 <- "|^[[:upper:]](?:[.-][[:upper:]]){1,2}\\.?$"
  full_regexx <- paste0(regexx1, regexx2)
  grepl(full_regexx, x, perl = TRUE)
}

# mini helper
# Tokens immediately following an apostrophe prefix in the same name.
.after_apostrophe <- function(tok, nm) {
  n <- length(tok)
  out <- logical(n)

  if (n > 1L) {
    out[-1L] <- nm[-1L] == nm[-n] &
      grepl("^[[:alpha:]]+'$", tok[-n])
  }

  out
} # hara will be TRUE with O' hara

# Surname particles: listed, lowercase-initial, or apostrophe prefix ("d'").
.is_particle <- function(tok, particles, mode = "both",
                         after_apostrophe = FALSE) {
  listed <- tolower(tok) %in% tolower(particles)
  apostrophe_prefix <- grepl("^[[:alpha:]]+'$", tok)
  lowercase <- grepl("^[[:lower:]]", tok) & !after_apostrophe

  switch(
    mode,
    list = listed | apostrophe_prefix,
    lowercase = lowercase | apostrophe_prefix,
    both = listed | lowercase | apostrophe_prefix
  )
} # (optionnally accept a lowercase name, e.g., "O'hara")

# Paste tokens (x, grouped contiguously by ascending grp) into one string
# per group, by position within the group; groups without tokens give NA.
.collapse <- function(x, grp, np) {
  out <- rep(NA_character_, np)
  if (!length(x)) {
    return(out)
  }
  pos <- .grp_cumsum(rep.int(1L, length(x)), grp)
  by_pos <- split(seq_along(x), pos)
  out[grp[by_pos[[1L]]]] <- x[by_pos[[1L]]]
  for (i in by_pos[-1L]) {
    out[grp[i]] <- paste(out[grp[i]], x[i])
  }
  out
}

# Stop unless `cols` holds unique names of existing columns of `x`.
.check_cols <- function(x, cols, arg, one = FALSE) {
  if (!is.character(cols) || anyDuplicated(cols) ||
      (one && length(cols) != 1L) || !all(cols %in% setdiff(names(x), c("", NA)))) {
    stop("`", arg, "` must ", if (one) "identify one column" else
      "contain unique column names present", " in `x`.", call. = FALSE)
  }
}
