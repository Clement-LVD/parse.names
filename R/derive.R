#helper
# Extract initials from hyphen-separated name components.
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
# Derive first names and initials from parsed given-name tokens.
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

  # Derived initials: "Jean-Pierre" -> "J P".
  derived <- rep(NA_character_, length(nodot))

  if (any(is_full)) {
    derived[is_full] <- .letters_of(nodot[is_full])
  }

  # Combine explicit and derived initials in token order.
  combined <- derived
  combined[is_initial] <- explicit[is_initial]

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
    )
  )
}