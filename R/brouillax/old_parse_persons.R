
# Parse a batch of personal names using a flattened token stream.
#
# p: character vector of cleaned, non-empty personal names.
# hc: logical vector indicating names containing a comma.
# surname_first: "auto", "yes" or "no".
# particles: recognized surname particles.
#
# Returns one character vector per parsed component.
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

  if (!is.logical(hc) || length(hc) != np || anyNA(hc)) {
    stop(
      "`hc` must be a non-missing logical vector matching `p`.",
      call. = FALSE
    )
  }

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

  # Split apostrophe prefixes from surname cores.
  p <- gsub(
    "([[:alpha:]]+')\\s*([[:alpha:]])",
    "\\1 \\2",
    p,
    perl = TRUE
  )

  # Split a name into tokens.
  tokenize <- function(x) {
    x <- gsub("[[:space:]]+", " ", trimws(x))
    if (!nzchar(x)) return(character())
    strsplit(x, " ", fixed = TRUE)[[1]]
  }

  # Remove and normalize a trailing suffix.
  remove_suffix <- function(x) {

    if (length(x) < 2L) {
      return(list(tokens = x, suffix = NA_character_))
    }

    key <- tolower(gsub(".", "", tail(x, 1L), fixed = TRUE))

    if (!grepl(.suffix_re, key)) {
      return(list(tokens = x, suffix = NA_character_))
    }

    list(
      tokens = head(x, -1L),
      suffix = .norm_suffix(key)
    )
  }

  # Split a surname into its particle and core.
  split_surname <- function(x) {

    if (!length(x)) {
      return(list(
        particle = NA_character_,
        last = NA_character_
      ))
    }

    is_particle <- .is_particle(
      x,
      particles,
      mode = "both"
    )

    # Also accept a single uppercase prefix in explicit
    # surname fields, e.g. "D Arcy".
    is_particle[1L] <- is_particle[1L] ||
      grepl("^[[:upper:]]$", x[1L])

    first_particle <- which(is_particle)

    if (!length(first_particle)) {
      return(list(
        particle = NA_character_,
        last = paste(x, collapse = " ")
      ))
    }

    start <- first_particle[1L]

    # Only consecutive particles immediately following
    # the first particle belong to the particle component.
    end <- start

    while (
      end < length(x) &&
      is_particle[end + 1L]
    ) {
      end <- end + 1L
    }

    list(
      particle = paste(x[start:end], collapse = " "),
      last = if (end < length(x)) {
        paste(x[(end + 1L):length(x)], collapse = " ")
      } else {
        NA_character_
      }
    )
  }

  # Parse one name.
  parse_one <- function(x, has_comma) {

    if (has_comma) {

      comma <- regexpr(",", x, fixed = TRUE)[1L]

      surname <- tokenize(substr(x, 1L, comma - 1L))
      given <- tokenize(substr(x, comma + 1L, nchar(x)))

      # A suffix can occur at the end of either field.
      given_suffix <- remove_suffix(given)

      if (!is.na(given_suffix$suffix)) {
        given <- given_suffix$tokens
        suffix <- given_suffix$suffix
      } else {
        surname_suffix <- remove_suffix(surname)
        surname <- surname_suffix$tokens
        suffix <- surname_suffix$suffix
      }

    } else {

      tokens <- tokenize(x)
      suffix_result <- remove_suffix(tokens)

      tokens <- suffix_result$tokens
      suffix <- suffix_result$suffix

      # Decide the orientation.
      last_is_initial <- length(tokens) > 1L &&
        .looks_like_initials(tail(tokens, 1L))

      is_surname_first <- switch(
        surname_first,
        yes = TRUE,
        no = FALSE,
        auto = last_is_initial
      )

      if (is_surname_first) {

        # Surname-first: trailing initials are given names.
        trailing <- .trail_run(
          .looks_like_initials(tokens),
          rep.int(1L, length(tokens))
        )

        if (!any(trailing)) {
          trailing[length(tokens)] <- TRUE
        }

        given <- tokens[trailing]
        surname <- tokens[!trailing]

      } else {

        # Given-first: the first token is reserved for
        # the given name. A particle can mark the beginning
        # of the surname from the second token onward.
        particle_candidates <- if (length(tokens) > 1L) {
          .is_particle(
            tokens[-1L],
            particles,
            mode = "both"
          )
        } else {
          logical()
        }

        if (length(particle_candidates) &&
            any(particle_candidates)) {

          start <- which(particle_candidates)[1L] + 1L

          given <- tokens[seq_len(start - 1L)]
          surname <- tokens[start:length(tokens)]

        } else {

          given <- head(tokens, -1L)
          surname <- tail(tokens, 1L)
        }
      }
    }

    surname_parts <- split_surname(surname)

    list(
      first = if (length(given)) {
        paste(given, collapse = " ")
      } else {
        NA_character_
      },
      particle = surname_parts$particle,
      last = surname_parts$last,
      suffix = suffix,
      given_tokens = gsub(".", "", given, fixed = TRUE)
    )
  }

  parsed <- lapply(
    seq_len(np),
    function(i) parse_one(p[i], hc[i])
  )

  given_lengths <- lengths(lapply(parsed, `[[`, "given_tokens"))

  list(
    first = vapply(parsed, `[[`, character(1), "first"),
    particle = vapply(parsed, `[[`, character(1), "particle"),
    last = vapply(parsed, `[[`, character(1), "last"),
    suffix = vapply(parsed, `[[`, character(1), "suffix"),
    given_tokens = unlist(
      lapply(parsed, `[[`, "given_tokens"),
      use.names = FALSE
    ),
    given_groups = rep.int(seq_len(np), given_lengths)
  )
}
