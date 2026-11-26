test_that(".letters_of extracts initials from hyphenated names", {

  x <- c(
    "Jean-François",
    "Jean-Pierre",
    "Marie-Claire",
    "Anne-Marie-Louise",
    "Xavier"
  )

  expect_identical(
    .letters_of(x),
    c("J F", "J P", "M C", "A M L", "X")
  )
})


test_that(".derive extracts first names and initials", {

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
    c("J F X", "J F X", "J P", "J A")
  )

  expect_identical(
    out$first_initials_explicit,
    c(NA_character_, "J F X", NA_character_, "J A")
  )

  expect_identical(
    out$first_initials_derived,
    c("J F X", NA_character_, "J P", NA_character_)
  )
})



test_that(".derive handles empty and missing groups", {

  out <- .derive(
    nodot = character(),
    grp = integer(),
    np = 2L
  )

  expect_identical(
    out$first_name,
    c(NA_character_, NA_character_)
  )

  expect_identical(
    out$first_initials,
    c(NA_character_, NA_character_)
  )

  expect_identical(
    out$first_initials_explicit,
    c(NA_character_, NA_character_)
  )

  expect_identical(
    out$first_initials_derived,
    c(NA_character_, NA_character_)
  )
})