test_that("resolve_homonyms validates its input and arguments", {
  x <- data.frame(
    author_name = "John Smith",
    year = 2020,
    orcid = "0000-0001"
  )

  # Input must be a data frame with unique column names.
  expect_error(resolve_homonyms("John Smith"), "data frame")

  duplicated_names <- data.frame(
    a = 1,
    b = 2,
    check.names = FALSE
  )
  names(duplicated_names) <- c("author_name", "author_name")

  expect_error(resolve_homonyms(duplicated_names), "data frame")

  # Column arguments must identify existing columns.
  expect_error(
    resolve_homonyms(x, name_col = "unknown"),
    "name_col"
  )
  expect_error(
    resolve_homonyms(x, name_col = c("author_name", "year")),
    "name_col"
  )
  expect_error(
    resolve_homonyms(x, year_col = "unknown"),
    "year_col"
  )
  expect_error(
    resolve_homonyms(x, proof_of_identity_cols = "unknown"),
    "proof_of_identity_cols"
  )

  # Logical arguments must be TRUE or FALSE.
  expect_error(resolve_homonyms(x, progress = 1), "Logical arguments")
  expect_error(
    resolve_homonyms(x, assign_ambiguous_to_largest = NA),
    "Logical arguments"
  )
  expect_error(
    resolve_homonyms(x, one_letter_particle_prefix = "TRUE"),
    "Logical arguments"
  )
  expect_error(
    resolve_homonyms(x, resolve_reversed_names = NULL),
    "Logical arguments"
  )

  # Existing output columns must not be overwritten.
  for (nm in c(
    "clean_name",
    "author_name_group",
    "author_id",
    "author_name_order_candidate",
    "author_name_resolved"
  )) {
    y <- x
    y[[nm]] <- 1

    expect_error(
      resolve_homonyms(y),
      "Output columns already exist"
    )
  }
})

test_that("resolve_homonyms handles empty input", {
  x <- data.frame(
    author_name = character(),
    year = numeric()
  )

  out <- resolve_homonyms(x, year_col = "year")

  expect_equal(nrow(out), 0L)
expect_true(all(c(
  "clean_name",
  "author_name_resolved",
  "author_id",
  "author_name_group",
  "author_name_order_candidate"
) %in% names(out)))
})

test_that("resolve_homonyms reports progress when requested", {
  x <- data.frame(
    author_name = c(
      "John Smith",
      "Jane Doe"
    )
  )

  messages <- capture.output(
    out <- resolve_homonyms(x, progress = TRUE)
  )

  expect_true(any(grepl(
    "Parsing and deduplicating name forms",
    messages,
    fixed = TRUE
  )))
  expect_true(any(grepl(
    "Preprocess name forms",
    messages,
    fixed = TRUE
  )))
  expect_true(any(grepl(
    "Resolving surname blocks",
    messages,
    fixed = TRUE
  )))
  expect_true(any(grepl(
    "Name resolution complete",
    messages,
    fixed = TRUE
  )))

  expect_equal(nrow(out), 2L)
})
#test results :
test_that("initial inclusion is order-independent", {
  x <- data.frame(
    author_name = c("Smith, J. P.", "Smith, P. J.", "Smith, J."),
    stringsAsFactors = FALSE
  )

  out <- resolve_homonyms( x, year_col = NULL  )

  expect_length(unique(out$author_name_group), 1L)
})

test_that("initial inclusion remains order-independent with three initials", {
  x <- data.frame(
    author_name = c(
      "Smith, J. P. X.",
      "Smith, X. J. P.",
      "Smith, P. J.",
      "Smith, J."
    ),
    stringsAsFactors = FALSE
  )

  out <- resolve_homonyms(x, year_col = NULL)

  expect_length(unique(out$author_name_group), 1L)
})


test_that("a compound given name explains optional component initials", {
  x <- data.frame(
    strange_names = c(
      "Jean-François Smith", "Smith, J-F", "Smith, J-M", "Smith, J."
    ),
    stringsAsFactors = FALSE
  )

  out <- resolve_homonyms(x, name_col = "strange_names")

  expect_length(unique(out$author_name_group), 1L)
})


test_that("separate complete given names do not make an internal initial optional", {
  x <- data.frame(
    author_name = c("Jean François Smith", "Smith, J-F", "Smith, J-M"),
    stringsAsFactors = FALSE
  )

  out <- resolve_homonyms(    x, year_col = NULL  )

  expect_gt(length(unique(out$author_name_group)), 1L)
  expect_false(out$author_name_group[2L] == out$author_name_group[3L])
})


test_that("a short form cannot bridge incompatible initial clusters", {
  x <- data.frame(
    author_name = c("Smith, J. P.", "Smith, J. X.", "Smith, J."),
    stringsAsFactors = FALSE
  )

  out <- resolve_homonyms(
    x, year_col = NULL, assign_ambiguous_to_largest = FALSE 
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
    x, year_col = NULL  )
  expect_length(unique(out$author_name_group), 1L)

  y <- data.frame(
    author_name = c("Oliver Hara", "O'Hara, J."),
    stringsAsFactors = FALSE
  )
  out_y <- resolve_homonyms(
    y, year_col = NULL  )
  expect_false(out_y$author_name_group[1L] == out_y$author_name_group[2L])
})


test_that("different known suffixes prevent a name-based match", {
  x <- data.frame(
    author_name = c("John Smith Jr.", "John Smith Sr."),
    stringsAsFactors = FALSE
  )

  out <- resolve_homonyms(
    x, year_col = NULL  )

  expect_false(out$author_name_group[1L] == out$author_name_group[2L])
})


test_that("persistent identifiers merge name groups in a second pass", {
  x <- data.frame(
    author_name = c("John Smith", "Jane Doe"),
    author_orcid = c(
      "0000-0002-1825-0097",
      "0000-0002-1825-0097"
    ),
    stringsAsFactors = FALSE
  )

  # without identity proof :
  out <- resolve_homonyms(x, year_col = NULL)

expect_false(out$author_name_group[1L] == out$author_name_group[2L])
expect_false(out$author_id[1L] == out$author_id[2L])
  # with identity proof :
  out <- resolve_homonyms(
  x,
  year_col = NULL,
  proof_of_identity_cols = "author_orcid"
)

expect_false(out$author_name_group[1L] == out$author_name_group[2L])
expect_equal(out$author_id[1L], out$author_id[2L])
  
  
})



test_that("simple two-token name-order inversions are flagged, not merged", {
  x <- data.frame(
    author_name = c("John Wang", "Wang John"),
    stringsAsFactors = FALSE
  )

  out <- resolve_homonyms(
    x, year_col = NULL ,resolve_reversed_names = F)

  expect_true(all(out$author_name_order_candidate))
  expect_false(out$author_name_group[1L] == out$author_name_group[2L])
})


test_that("single-letter apostrophe particles provide a surname alias", {
  x <- data.frame(
    author_name = c("John O'Hara", "John Ohara"),
    stringsAsFactors = FALSE
  )

  out <- resolve_homonyms(
    x, year_col = NULL)

  expect_equal(out$author_name_group[1L], out$author_name_group[2L])
})

test_that("single-letter apostrophe particle aliases can be disabled", {
  x <- data.frame(
    author_name = c("John O'Hara", "John Ohara"),
    stringsAsFactors = FALSE
  )

  out <- resolve_homonyms(
    x,
    year_col = NULL,
    one_letter_particle_prefix = FALSE
  )

  expect_false(
    out$author_name_group[1L] == out$author_name_group[2L]
  )
})

test_that("surname aliases do not override incompatible given names", {
  x <- data.frame(
    author_name = c("John O'Hara", "Jane Ohara"),
    stringsAsFactors = FALSE
  )

  out <- resolve_homonyms(x, year_col = NULL)

  expect_false(
    out$author_name_group[1L] == out$author_name_group[2L]
  )
})

test_that("multi-letter apostrophe particles do not provide surname aliases", {
  x <- data.frame(
    author_name = c("John Del Angelo", "John Dangelo"),
    stringsAsFactors = FALSE
  )

  out <- resolve_homonyms(x, year_col = NULL)

  expect_false(
    out$author_name_group[1L] == out$author_name_group[2L]
  )
})

#BUT :
test_that("single-letter apostrophe aliases still match without a primary match", {
  x <- data.frame(
    author_name = c("John O'Hara", "John Ohara"),
    stringsAsFactors = FALSE
  )

  out <- resolve_homonyms(
    x,
    year_col = NULL,
    one_letter_particle_prefix = TRUE
  )

  expect_equal(
    out$author_name_group[1L],
    out$author_name_group[2L]
  )
})

#HERE SO TRICKY EXAMPLE :

test_that("particles are not considered as alias if one_letter_particle_prefix = F", {

  x <- data.frame(
    author_name = c("John Del Angelo", "John D'angelo", "John Dangelo"),
    stringsAsFactors = FALSE
  )
#NOTE THAT WITH THE one_letter_particle_prefix set to FALSE : 
  # particles are excluded AND no alias with one-letter particle
  #  Dangelo will be different from D'angelo
  out <- resolve_homonyms(x, one_letter_particle_prefix = F, year_col = NULL)
  #since particle are excluded Del Angelo will be merged with D'angelo
  expect_true(
    out$author_name_group[1L] == out$author_name_group[2L]
  )

  #  BUT WITH one_letter_particle_prefix set to TRUE : Dangelo will be united with D'Angelo
  out <- resolve_homonyms(x, one_letter_particle_prefix = TRUE, year_col = NULL)
  #ONLY A SINGLE GROUP !
  expect_equal(
    unique(out$author_name_group), 1 )

})

test_that("known suffixes are removed before name comparison", {
  x <- data.frame(
    author_name = c("John Smith", "John Smith Jr."),
    stringsAsFactors = FALSE
  )

  out <- resolve_homonyms(x, year_col = NULL)

  expect_equal(
    out$author_name_group[1L],
    out$author_name_group[2L]
  )
})

# resolving the most recent alias

test_that("the most recent valid name is selected as representative", {
  x <- data.frame(
    author_name = c(
      "John Smith",
      "J. Smith",
      "John Smith"
    ),
    year = c(2020, 2022, 2021)
  )

  out <- resolve_homonyms(x, year_col = "year")

  expect_length(unique(out$author_name_group), 1L)
  expect_true(all(out$author_name_resolved == "J. Smith"))
})

test_that("missing years do not prevent representative name selection", {
  x <- data.frame(
    author_name = c(
      "John Smith",
      "J. Smith",
      "John Smith"
    ),
    year = c(2020, NA, 2022)
  )

  out <- resolve_homonyms(x, year_col = "year")

  expect_true(all(out$author_name_resolved == "John Smith"))
})
