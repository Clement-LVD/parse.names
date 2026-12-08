
# Split a name into tokens.
.tokenize_name <- function(x) {

  x <- gsub(
    "([[:alpha:]]+')\\s*([[:alpha:]])",
    "\\1 \\2",
    x,
    perl = TRUE
  )

  x <- trimws(gsub("[[:space:]]+", " ", x))

  if (!nzchar(x)) {
    return(character())
  }

  strsplit(x, " ", fixed = TRUE)[[1]]
}


# Remove a recognized suffix from the end of a token vector.
.strip_suffix <- function(tokens, min_length = 2L) {

  if (length(tokens) < min_length) {
    return(list(tokens = tokens, suffix = NA_character_))
  }

  key <- tolower(gsub(".", "", tokens[length(tokens)], fixed = TRUE))

  if (!grepl(.suffix_re, key)) {
    return(list(tokens = tokens, suffix = NA_character_))
  }

  list(
    tokens = tokens[-length(tokens)],
    suffix = .norm_suffix(key)
  )
}


# Separate leading surname particles from the surname core.
.split_surname <- function(tokens, particles, explicit_prefix = FALSE) {

  if (length(tokens) < 2L) {
    return(list(particle = NA_character_, last = if (length(tokens)) {
      paste(tokens, collapse = " ")
    } else {
      NA_character_
    }))
  }

  is_particle <- .is_particle(tokens, particles, mode = "both")

  if (explicit_prefix) {
    is_particle[1L] <- is_particle[1L] |
      grepl("^[[:upper:]]$", tokens[1L])
  }

  n_particle <- match(FALSE, is_particle, nomatch = length(tokens) + 1L) - 1L

  if (n_particle < 1L || n_particle >= length(tokens)) {
    return(list(
      particle = NA_character_,
      last = paste(tokens, collapse = " ")
    ))
  }

  list(
    particle = paste(tokens[seq_len(n_particle)], collapse = " "),
    last = paste(tokens[-seq_len(n_particle)], collapse = " ")
  )
}


# Parse one personal name.
# here : we first look for the 1st particle after the 1st token ,
# Verif if this particle is followed by at least one complete token (not a particle).
#IF YES : Begin of a last name / IF NO : usual rules, all the tokens except the 1st one are the first name 
.parse_one_person <- function(
  x,
  has_comma,
  surname_first,
  particles
) {

  suffix <- NA_character_

  if (has_comma) {

    fields <- strsplit(x, ",", fixed = TRUE)[[1]]

    surname <- .tokenize_name(fields[1L])

    given <- unlist(
      lapply(fields[-1L], .tokenize_name),
      use.names = FALSE
    )

    # Prefer a suffix after the given-name field.
    result <- .strip_suffix(
      given,
      min_length = if (length(surname)) 1L else 2L
    )

    if (!is.na(result$suffix)) {
      given <- result$tokens
      suffix <- result$suffix
    } else {
      result <- .strip_suffix(surname)
      surname <- result$tokens
      suffix <- result$suffix
    }

  } else {

    tokens <- .tokenize_name(x)

    result <- .strip_suffix(tokens)
    tokens <- result$tokens
    suffix <- result$suffix

    given <- character()
    surname <- tokens

    if (length(tokens) > 1L) {

      initials <- .looks_like_initials(tokens)

      is_surname_first <- surname_first == "yes" ||
        (surname_first == "auto" && initials[length(initials)])

      if (is_surname_first) {

        trailing <- .trail_run(initials, rep.int(1L, length(tokens)))

        # Keep at least one token in the surname field.
        if (all(trailing)) {
          trailing[1L] <- FALSE
        }

        # In forced surname-first mode, use the final token
        # as the given name when no final initials are present.
        if (!any(trailing)) {
          trailing[length(tokens)] <- TRUE
        }

        given <- tokens[trailing]
        surname <- tokens[!trailing]

           } else {

        is_particle <- .is_particle(
          tokens,
          particles,
          mode = "both"
        )

        boundary <- which(
          is_particle & seq_along(tokens) > 1L
        )[1L]

        if (!is.na(boundary) &&
            boundary < length(tokens) &&
            any(!is_particle[seq.int(boundary + 1L, length(tokens))])) {

          given <- tokens[seq_len(boundary - 1L)]
          surname <- tokens[seq.int(boundary, length(tokens))]

        } else {

          given <- tokens[-length(tokens)]
          surname <- tokens[length(tokens)]
        }
      }
    }
  }

  surname_parts <- .split_surname(
    surname,
    particles,
    explicit_prefix = has_comma
  )

  nodot <- gsub(".", "", given, fixed = TRUE)

  list(
    first = if (length(nodot)) paste(nodot, collapse = " ") else NA_character_,
    particle = surname_parts$particle,
    last = surname_parts$last,
    suffix = suffix,
    given_tokens = nodot
  )
}


# Parse a batch of personal names.
.parse_persons <- function(
  p,
  hc,
  surname_first = "auto",
  particles = .particles
) {

  surname_first <- match.arg(
    surname_first,
    c("auto", "yes", "no")
  )

  if (!is.character(p) || anyNA(p) || any(!nzchar(trimws(p)))) {
    stop(
      "`p` must contain non-missing, non-empty character strings.",
      call. = FALSE
    )
  }

  np <- length(p)

  if (!np) {
    return(list(
      first = character(),
      last = character(),
      particle = character(),
      suffix = character(),
      given_tokens = character(),
      given_groups = integer()
    ))
  }

  if (!is.logical(hc) || length(hc) != np || anyNA(hc)) {
    stop(
      "`hc` must be a non-missing logical vector matching `p`.",
      call. = FALSE
    )
  }

  parsed <- lapply(
    seq_len(np),
    function(i) {
      .parse_one_person(p[i], hc[i], surname_first, particles)
    }
  )

  given <- lapply(parsed, `[[`, "given_tokens")

  field <- function(name) {
    vapply(parsed, `[[`, character(1), name)
  }

  list(
    first = field("first"),
    particle = field("particle"),
    last = field("last"),
    suffix = field("suffix"),
    given_tokens = unlist(given, use.names = FALSE),
    given_groups = rep.int(seq_len(np), lengths(given))
  )
}
