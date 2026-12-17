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

  expect_identical(out$forms, forms)
  expect_identical(
    out$candidate,
    rep(FALSE, length(forms$key))
  )
})

test_that("form mapping remains valid after twisting", {
  parsed <- parse_names(c(
    "John Wang", "Wang John", "John Wang", "Paul Smith"
  ))
  forms <- .prepare_forms_resolve(parsed)

  out <- .resolve_reversed_names(forms, TRUE, resolve = TRUE)
  forms_out <- out$forms

  expect_length(forms_out$id, length(forms$id))
  expect_true(all(forms_out$id >= 1L))
  expect_true(all(forms_out$id <= length(forms_out$key)))
  expect_equal(length(unique(forms_out$id)), length(forms_out$key))
})


test_that("multi-token given names are not twisted", {
  parsed <- parse_names(c(
    "John Paul Wang", "Wang John Paul"
  ))
  forms <- .prepare_forms_resolve(parsed)

  out <- .resolve_reversed_names(forms, TRUE)

  expect_identical(out$forms, forms)
  expect_false(any(out$candidate))
})


test_that("inversion candidates are flagged independently of resolution", {
  x <- data.frame(
    author_name = c("John Wang", "Wang John", "Paul Smith")
  )

  out_false <- resolve_homonyms(
    x, resolve_reversed_names = FALSE
  )
  out_true <- resolve_homonyms(
    x, resolve_reversed_names = TRUE
  )

  expect_identical(
    out_false$author_name_order_candidate,
    c(TRUE, TRUE, FALSE)
  )
  expect_identical(
    out_true$author_name_order_candidate,
    out_false$author_name_order_candidate
  )
})

test_that("inversion candidates are mapped back to all occurrences", {
  x <- data.frame(
    author_name = c(
      "John Wang",
      "Paul Smith",
      "John Wang",
      "Wang John"
    )
  )

  out <- resolve_homonyms(x)

  expect_identical(
    out$author_name_order_candidate,
    c(TRUE, FALSE, TRUE, TRUE)
  )
})

test_that("reversed-name helper always returns a consistent structure", {
  forms <- .prepare_forms_resolve(parse_names(c(
    "John Wang", "Paul Smith"
  )))

  out <- .resolve_reversed_names(forms)

  expect_named(out, c("forms", "candidate"))
  expect_identical(out$forms, forms)
  expect_identical(out$candidate, c(FALSE, FALSE))
})
