
test_that("lead_run identifies leading TRUE sequences", {

  flag <- c(
    TRUE, TRUE, FALSE, TRUE,
    FALSE, TRUE, FALSE, FALSE
  )
  grp <- c(1, 1, 1, 1, 2, 2, 2, 2)
expect_identical(
  .lead_run(flag, grp),
  c(TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE)
)

  expect_identical(
    .lead_run(logical(), integer()),
    logical()
  )
})


test_that("trail_run identifies trailing TRUE sequences", {

  flag <- c(
    FALSE, TRUE, TRUE, TRUE,
    TRUE, FALSE, TRUE, TRUE
  )
  grp <- c(1, 1, 1, 1, 2, 2, 2, 2)

  expect_identical(
    .trail_run(flag, grp),
    c(FALSE, TRUE, TRUE, TRUE, FALSE, FALSE, TRUE, TRUE)
  )

  expect_identical(
    .trail_run(logical(), integer()),
    logical()
  )
})


test_that("looks_like_initials recognizes uppercase initials", {

  x <- c(
   "J", "J.A.", "J-F",
    "John", "Jean-Pierre", "abcd",
    "", NA_character_
  )

  expect_identical(
    .looks_like_initials(x),
    c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE)
  )
})


test_that("is_particle recognizes listed and lowercase particles", {

  x <- c(
    "de", "van", "Von", "O'", "Smith", "LA"
  )

  particles <- c("de", "van")

  expect_identical(
    .is_particle(x, particles, mode = "list"),
    c(TRUE, TRUE, FALSE, TRUE, FALSE, FALSE)
  )

  expect_identical(
    .is_particle(x, particles, mode = "lowercase"),
    c(TRUE, TRUE, FALSE, TRUE, FALSE, FALSE)
  )

  expect_identical(
    .is_particle(x, particles, mode = "both"),
    c(TRUE, TRUE, FALSE, TRUE, FALSE, FALSE)
  )
})

test_that("is_particle supports distinct recognition modes", {

  x <- c("de", "van", "Von", "O'", "Smith", "la")
  particles <- "van"

  expect_identical(
    .is_particle(x, particles, mode = "list"),
    c(FALSE, TRUE, FALSE, TRUE, FALSE, FALSE)
  )

  expect_identical(
    .is_particle(x, particles, mode = "lowercase"),
    c(TRUE, TRUE, FALSE, TRUE, FALSE, TRUE)
  )

  expect_identical(
    .is_particle(x, particles, mode = "both"),
    c(TRUE, TRUE, FALSE, TRUE, FALSE, TRUE)
  )
})
test_that("collapse combines tokens by group", {

  x <- c("Jean", "Pierre", "Dupont", "Marie", "Curie")
  grp <- c(1L, 1L, 1L, 2L, 2L)
  mask <- c(TRUE, TRUE, FALSE, TRUE, FALSE)

  expect_identical(
    .collapse(x[mask], grp[mask], np = 2L),
    c("Jean Pierre", "Marie")
  )
})
test_that("collapse returns NA for groups without tokens", {
  expect_identical(
    .collapse(c("Jean", "Pierre"), c(1L, 1L), np = 3L),
    c("Jean Pierre", NA_character_, NA_character_)
  )
})

test_that("collapse preserves groups without selected tokens", {

  x <- c("Jean", "Dupont", "Marie")
  grp <- c(1L, 1L, 2L)
  mask <- c(TRUE, FALSE, FALSE)

  expect_identical(
    .collapse(x[mask], grp[mask], np = 3L),
    c("Jean", NA_character_, NA_character_)
  )
})


test_that("collapse handles an empty selection", {

  mask <- c(FALSE, FALSE)

  expect_identical(
    .collapse(
      c("Jean", "Dupont")[mask],
      grp = c(1L, 1L)[mask],
      np = 1L
    ),
    NA_character_
  )
})