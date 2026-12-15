
test_that(".derive distinguishes conventional and complete initials", {
  nodot <- c(
    "Jean-François", "Xavier",
    "J", "F", "X",
    "Jean-Pierre",
    "J", "A"
  )

  grp <- c(
    1L, 1L,
    2L, 2L, 2L,
    3L,
    4L, 4L
  )

  out <- .derive(nodot, grp, np = 4L)

  expect_identical(
    out$first_name,
    c("Jean-François", NA_character_, "Jean-Pierre", NA_character_)
  )

  expect_identical(
    out$first_initials,
    c("J X", "J F X", "J", "J A")
  )

  expect_identical(
    out$first_initials_explicit,
    c(NA_character_, "J F X", NA_character_, "J A")
  )

  expect_identical(
    out$first_initials_derived,
    c("J X", NA_character_, "J", NA_character_)
  )

  expect_identical(
    out$complete_initials,
    c("J F X", "J F X", "J P", "J A")
  )
})

test_that("explicit initial tokens preserve their original boundaries", {

  out <- parse_names(c(
    "Smith, J-F X.",
    "Smith, J. F. X.",
    "Smith, J.-F. X.",
    "Smith, Jean-François Paul",
    "Smith, Jean François Paul"
  ))

  expect_identical(
    unname(unclass(out$first_initials_explicit_tokens)),
    list(
      c("J-F", "X"),
      c("J", "F", "X"),
      c("J-F", "X"),
      character(),
      character()
    )
  )

  expect_identical(
    unname(unclass(out$first_names_norm)),
    list(
      character(),
      character(),
      character(),
      c("jean francois", "paul"),
      c("jean", "francois", "paul")
    )
  )
})
