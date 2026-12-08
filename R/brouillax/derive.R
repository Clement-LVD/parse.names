#helper

# Extract all initials from hyphen-separated name components.
.letters_of <- function(x) {

  parts <- strsplit(
    gsub("-", " ", x, fixed = TRUE),
    " ",
    fixed = TRUE
  )

  vapply(
    parts,
    function(z) {
      z <- z[nzchar(z)]
      paste0(substring(z, 1L, 1L), collapse = " ")
    },
    character(1),
    USE.NAMES = FALSE
  )
}


# Extract one initial per given-name token.
.first_letters_of <- function(x) {
  substring(x, 1L, 1L)
}


# Derive first names and initials from parsed given-name tokens.
.derive <- function(nodot, grp, np) {

  is_initial <- .looks_like_initials(nodot)
  is_full <- !is_initial

  # Extract the first complete given name in each group.
  first_name <- rep(NA_character_, np)

  full_grp <- grp[is_full]
  full_names <- nodot[is_full]

  first_full <- !duplicated(full_grp)

  first_name[full_grp[first_full]] <- full_names[first_full]

  # Explicit initials: "J", "J-F", "JA".
  explicit <- rep(NA_character_, length(nodot))

  if (any(is_initial)) {
    z <- gsub("[^[:alpha:]]", "", nodot[is_initial])

    explicit[is_initial] <- vapply(
      strsplit(z, "", fixed = TRUE),
      paste,
      collapse = " ",
      FUN.VALUE = character(1)
    )
  }

  # Conventional initials: one per given-name token.
  derived <- rep(NA_character_, length(nodot))

  if (any(is_full)) {
    derived[is_full] <- .first_letters_of(nodot[is_full])
  }

  # Complete initials: one per component, including hyphenated names.
  complete_derived <- rep(NA_character_, length(nodot))

  if (any(is_full)) {
    complete_derived[is_full] <- .letters_of(nodot[is_full])
  }

  # Combine initials in their original token order.
  combined <- derived
  combined[is_initial] <- explicit[is_initial]

  complete_combined <- complete_derived
  complete_combined[is_initial] <- explicit[is_initial]

  list(
    first_name = first_name,

    first_initials = .collapse(
      combined, grp, rep(TRUE, length(grp)), np
    ),

    first_initials_explicit = .collapse(
      explicit, grp, is_initial, np
    ),

    first_initials_derived = .collapse(
      derived, grp, is_full, np
    ),

    complete_initials = .collapse(
      complete_combined, grp, rep(TRUE, length(grp)), np
    )
  )
}
