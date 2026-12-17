test_that("two-token inversions are resolved when enabled", {
  x <- data.frame(
    author_name = c("John Wang", "Wang John")
  )

  out <- resolve_homonyms(x, year_col = NULL)
  expect_false(out$author_name_group[1L] == out$author_name_group[2L])

  out <- resolve_homonyms(
    x, year_col = NULL, resolve_reversed_names = TRUE
  )
  expect_equal(
    out$author_name_group[1L],
    out$author_name_group[2L]
  )
})


test_that("inversions can match a one-letter particle surname", {
  x <- data.frame(
    author_name = c("John O'Smith", "Smith John")
  )

  out <- resolve_homonyms(
    x, year_col = NULL, resolve_reversed_names = TRUE
  )

  expect_equal(
    out$author_name_group[1L],
    out$author_name_group[2L]
  )
})


test_that("particle matching respects one_letter_particle_prefix", {
  x <- data.frame(
    author_name = c("John O'Smith", "Smith John")
  )

  out <- resolve_homonyms(
    x,
    year_col = NULL,
    one_letter_particle_prefix = FALSE,
    resolve_reversed_names = TRUE
  )

  expect_false(
    out$author_name_group[1L] == out$author_name_group[2L]
  )
})


test_that("unmatched forms are unchanged", {
  parsed <- parse_names(c("John Wang", "Paul Smith"))
  forms <- .prepare_forms_resolve(parsed)

  out <- .resolve_reversed_names(forms, TRUE)

  expect_identical(out, forms)
})


test_that("form mapping remains valid after twisting", {
  parsed <- parse_names(c(
    "John Wang", "Wang John", "John Wang", "Paul Smith"
  ))
  forms <- .prepare_forms_resolve(parsed)

  out <- .resolve_reversed_names(forms, TRUE)

  expect_length(out$id, nrow(parsed))
  expect_true(all(out$id >= 1L))
  expect_true(all(out$id <= length(out$key)))
  expect_equal(length(unique(out$id)), length(out$key))
})


test_that("multi-token given names are not twisted", {
  parsed <- parse_names(c(
    "John Paul Wang", "Wang John Paul"
  ))
  forms <- .prepare_forms_resolve(parsed)

  out <- .resolve_reversed_names(forms, TRUE)

  expect_identical(out, forms)
})