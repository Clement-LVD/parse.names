test_that("initial inclusion is order-independent", {
  x <- data.frame(
    author_name = c("Smith, J. P.", "Smith, P. J.", "Smith, J."),
    stringsAsFactors = FALSE
  )

  out <- resolve_homonyms(
    x, year_col = NULL, proof_of_identity_cols = character()
  )

  expect_length(unique(out$author_name_group), 1L)
})


test_that("a compound given name explains optional component initials", {
  x <- data.frame(
    author_name = c(
      "Jean-François Smith", "Smith, J-F", "Smith, J-M", "Smith, J."
    ),
    stringsAsFactors = FALSE
  )

  out <- resolve_homonyms(
    x, year_col = NULL, proof_of_identity_cols = character()
  )

  expect_length(unique(out$author_name_group), 1L)
})


test_that("separate complete given names do not make an internal initial optional", {
  x <- data.frame(
    author_name = c("Jean François Smith", "Smith, J-F", "Smith, J-M"),
    stringsAsFactors = FALSE
  )

  out <- resolve_homonyms(
    x, year_col = NULL, proof_of_identity_cols = character()
  )

  expect_gt(length(unique(out$author_name_group)), 1L)
  expect_false(out$author_name_group[2L] == out$author_name_group[3L])
})


test_that("a short form cannot bridge incompatible initial clusters", {
  x <- data.frame(
    author_name = c("Smith, J. P.", "Smith, J. X.", "Smith, J."),
    stringsAsFactors = FALSE
  )

  out <- resolve_homonyms(
    x, year_col = NULL, ambiguous = "keep_na",
    proof_of_identity_cols = character()
  )

  expect_false(out$author_name_group[1L] == out$author_name_group[2L])
  expect_false(out$author_name_group[3L] %in% out$author_name_group[1:2])
})


test_that("particle initials explain explicit initials but not derived initials", {
  x <- data.frame(
    author_name = c("John O'Hara", "O'Hara, J. O.", "Hara, J."),
    stringsAsFactors = FALSE
  )

  out <- resolve_homonyms(
    x, year_col = NULL, proof_of_identity_cols = character()
  )
  expect_length(unique(out$author_name_group), 1L)

  y <- data.frame(
    author_name = c("Oliver Hara", "O'Hara, J."),
    stringsAsFactors = FALSE
  )
  out_y <- resolve_homonyms(
    y, year_col = NULL, proof_of_identity_cols = character()
  )
  expect_false(out_y$author_name_group[1L] == out_y$author_name_group[2L])
})


test_that("different known suffixes prevent a name-based match", {
  x <- data.frame(
    author_name = c("John Smith Jr.", "John Smith Sr."),
    stringsAsFactors = FALSE
  )

  out <- resolve_homonyms(
    x, year_col = NULL, proof_of_identity_cols = character()
  )

  expect_false(out$author_name_group[1L] == out$author_name_group[2L])
})


test_that("persistent identifiers merge name groups in a second pass", {
  x <- data.frame(
    author_name = c("John Smith", "Jane Doe"),
    author_orcid = c(
      "https://orcid.org/0000-0002-1825-0097",
      "0000-0002-1825-0097"
    ),
    stringsAsFactors = FALSE
  )

  out <- resolve_homonyms(x, year_col = NULL)

  expect_false(out$author_name_group[1L] == out$author_name_group[2L])
  expect_equal(out$author_id[1L], out$author_id[2L])
})


test_that("simple two-token name-order inversions are flagged, not merged", {
  x <- data.frame(
    author_name = c("John Wang", "Wang John"),
    stringsAsFactors = FALSE
  )

  out <- resolve_homonyms(
    x, year_col = NULL, proof_of_identity_cols = character()
  )

  expect_true(all(out$author_name_order_candidate))
  expect_false(out$author_name_group[1L] == out$author_name_group[2L])
})


test_that("single-letter apostrophe particles provide a surname alias", {
  x <- data.frame(
    author_name = c("John O'Hara", "John Ohara"),
    stringsAsFactors = FALSE
  )

  out <- resolve_homonyms(
    x, year_col = NULL, proof_of_identity_cols = character()
  )

  expect_equal(out$author_name_group[1L], out$author_name_group[2L])
})
