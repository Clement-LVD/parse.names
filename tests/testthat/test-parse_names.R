test_that("parse_names preserves input length and missing values", {

  x <- c(
    first = "Smith, John",
    missing = NA_character_,
    empty = "",
    whitespace = "   ",
    fourth = "Jones, Jane"
  )

  out <- parse_names(x)

  expect_equal(nrow(out), length(x))
  expect_identical(unname(out$original), unname(x))

  expect_true(is.na(out$first[2]))
  expect_true(is.na(out$first[3]))
  expect_true(is.na(out$first[4]))

  expect_equal(out$last[c(1, 5)], c("Smith", "Jones"))
})

test_that("removes apostrophes from particle initials", {

  x <- parse_names(c(
    "Jean O'Hara",
    "D'Arcy, John",
    "Jean de la Fontaine",
    "Jean Van der Berg"
  ))

  expect_equal(x$particle_initials, c(
    "O",
    "D",
    "d l",
    "V d"
  ))
})

test_that("parsing handles distinct names only once and restores duplicates", {

  x <- c(
    "Smith, John",
    "Dupont, Jean-Pierre",
    "Smith, John",
    "Martin, J-F",
    "Dupont, Jean-Pierre"
  )

  out <- parse_names(x)

  expect_equal(nrow(out), length(x))

  expect_identical(out$first[1], out$first[3])
  expect_identical(out$last[1], out$last[3])

  expect_identical(out$first[2], out$first[5])
  expect_identical(out$last[2], out$last[5])
})


test_that("initial detection distinguishes initials from uppercase names", {

  x <- c(
    "J",
    "J.",
    "J-F",
    "J.A.",
    "LEE",
    "WANG",
    "Jean-Pierre"
  )

  expect_identical(
    .looks_like_initials(x),
    c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE)
  )
})


test_that("compound given names produce multiple derived initials", {

  out <- parse_names(c(
    "Dupont, Jean-Pierre",
    "Martin, Anne-Marie"
  ))

  expect_equal(out$first_initials_derived[1], "J P")
  expect_equal(out$first_initials_derived[2], "A M")
})
test_that("parsing handles distinct names only once and restores duplicates", {

  x <- c(
    "Smith, John",
    "Dupont, Jean-Pierre",
    "Smith, John",
    "Martin, J-F",
    "Dupont, Jean-Pierre"
  )

  out <- parse_names(x)

  expect_equal(nrow(out), length(x))

  expect_identical(out$first[1], out$first[3])
  expect_identical(out$last[1], out$last[3])

  expect_identical(out$first[2], out$first[5])
  expect_identical(out$last[2], out$last[5])
})