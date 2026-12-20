test_that(".order_candidates_resolve detects reversed name forms", {
  f <- list(
    single = c(TRUE, TRUE, TRUE),
    full = list("john", "wang", "mary"),
    derived = list("j", "w", "m"),
    explicit = list(character(), character(), character()),
    particles = list(character(), character(), character()),
    suffix = rep(NA_character_, 3),
    last_core = c("wang", "john", "jones")
  )

  expect_equal(
    .order_candidates_resolve(f),
    c(TRUE, TRUE, FALSE)
  )
})

test_that(".order_candidates_resolve returns FALSE with fewer than two candidates", {
  f <- list(
    single = c(TRUE, FALSE),
    full = list("john", "wang"),
    derived = list("j", "w"),
    explicit = list(character(), character()),
    particles = list(character(), character()),
    suffix = rep(NA_character_, 2),
    last_core = c("wang", "john")
  )

  expect_identical(
    .order_candidates_resolve(f),
    c(FALSE, FALSE)
  )
})


test_that(".order_candidates_resolve detects duplicated self-reversing names", {
  f <- list(
    single = c(TRUE, TRUE),
    full = list("wang", "wang"),
    derived = list("w", "w"),
    explicit = list(character(), character()),
    particles = list(character(), character()),
    suffix = rep(NA_character_, 2),
    last_core = c("wang", "wang")
  )

  expect_identical(
    .order_candidates_resolve(f),
    c(TRUE, TRUE)
  )
})