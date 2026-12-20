# test EXPLICATIFS :

test_that("parse_names separates given names and surname components", {

  x <- c(
    "van der Berg, Jan",
    "de la Cruz, Ana",
    "Jean-Pierre de La Fontaine"
  )

  out <- parse_names(x)

  # Surname particles are separated from the surname core.
  expect_equal(
    out$particle,
    c("van der", "de la", "de La")
  )

  expect_equal(
  out$last,
  c("van der Berg", "de la Cruz", "de La Fontaine")
)

expect_equal(
  out$last_core,
  c("Berg", "Cruz", "Fontaine")
)

  # Given names and compound given names are preserved.
  expect_equal(
    out$first,
    c("Jan", "Ana", "Jean-Pierre")
  )
})


test_that("parse_names recognizes apostrophe prefixes", {

  x <- c(
    "O'Brian, John",
    "Brian, John",
    "D'Arcy, William",
    "Arcy, William"
  )

  out <- parse_names(x)

  expect_equal(
    out$particle,
    c("O'", NA_character_, "D'", NA_character_)
  )

 expect_equal(
  out$last,
  c("O' Brian", "Brian", "D' Arcy", "Arcy")
)

expect_equal(
  out$last_core,
  c("Brian", "Brian", "Arcy", "Arcy")
)
  # The surname core normalization ignores recognized prefixes.
  expect_equal(
    out$last_core_norm,
    c("brian", "brian", "arcy", "arcy")
  )
})


test_that("parse_names distinguishes explicit and derived initials", {

  x <- c(
    "Smith, J.A.",
    "Smith, JA",
    "Smith, John A.",
    "Smith, Jean-Pierre"
  )

  out <- parse_names(x)

  # Explicit initials are extracted from the input.
  expect_equal(
    out$first_initials_explicit,
    c("J A", "J A", "A", NA_character_)
  )

  expect_equal(
    out$first_initials_derived,
    c(NA_character_, NA_character_, "J", "J")
  )

  expect_equal(
    out$complete_initials,
    c("J A", "J A", "J A", "J P")
  )

  # The first complete given name is retained separately.
  expect_equal(
    out$first_name,
    c(NA_character_, NA_character_, "John", "Jean-Pierre")
  )
})


test_that("parse_names provides distinct surname normalizations", {

  x <- c(
    "O'Connor, Patrick",
    "Connor, Patrick",
    "van der Berg, Jan",
    "Berg, Jan"
  )

  out <- parse_names(x)

  # Strict normalization preserves surname particles.
  expect_equal(
  out$last_norm,
  c("oconnor", "connor", "van der berg", "berg")
)

expect_equal(
  out$last_core_norm,
  c("connor", "connor", "berg", "berg")
)
})

# autres tests classiques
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
    "JA",
    "LEE",
    "WANG",
    "Jean-Pierre"
  )

  expect_identical(
    .looks_like_initials(x),
    c(TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE)
  )
})

test_that("given names distinguish conventional and complete initials", {

  out <- parse_names(c(
    "Dupont, Jean-Pierre",
    "Martin, Anne-Marie",
    "Durand, Jean-Pierre René",
    "Martin, Jean-Pierre-René-Paul"
  ))

  # One conventional initial per given name.
  expect_equal(
    out$first_initials_derived,
    c("J", "A", "J R", "J")
  )

  # All component initials are retained.
  expect_equal(
    out$complete_initials,
    c("J P", "A M", "J P R", "J P R P")
  )

  expect_equal(
    out$complete_initials_norm,
    c("j p", "a m", "j p r", "j p r p")
  )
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

test_that("surname_first = never ignores leading surname particles", {
  out <- parse_names("Van der Berg Jean", surname_first = "never")

  expect_equal(out$first, "Van der Berg")
  expect_equal(out$last, "Jean")
  expect_true(is.na(out$particle))
  expect_equal(out$parse_scenario, "given_first")
})

# O'hara (lowercased name) will be recognized as a name, such as O'Hara.
 test_that("apostrophe prefixes preserve lowercase surname cores", {
  out <- parse_names(c(
    "Jean-François O'Hara",
    "Jean-François O'hara"
  ))

  expect_equal(out$first, rep("Jean-François", 2))
  expect_equal(out$particle, rep("O'", 2))
 expect_equal(out$last, c("O' Hara", "O' hara"))
expect_equal(out$last_core, c("Hara", "hara"))
expect_equal(out$last_core_norm, rep("hara", 2))
  expect_equal(out$first_initials_derived, rep("J", 2))
  expect_equal(out$complete_initials, rep("J F", 2))
})

test_that("all complete given names are extracted", {

  out <- parse_names(c(
    "Smith, John Frank",
    "Smith, Jean-François Marc",
    "Smith, David M.",
    "Win, Daw Tin Tin",
    "Smith, Jean-Pierre-René-Paul"
  ))

  expect_identical(
    unname(unclass(out$first_names_norm)),
    list(
      c("john", "frank"),
      c("jean francois", "marc"),
      "david",
      c("daw", "tin", "tin"),
      "jean pierre rene paul"
    )
  )
})

test_that("complete given names are extracted across parsing scenarios", {

  out <- parse_names(c(
    "Smith, John Frank",
    "Van der Berg John Frank",
    "Van der Berg J F",
    "John Frank Van der Berg"
  ))

  expect_identical(
    unname(unclass(out$first_names_norm)),
    list(
      c("john", "frank"),
      c("john", "frank"),
      character(),
      c("john", "frank")
    )
  )
})

#parse name add a derived col :
test_that("explicit initial tokens do not change flattened initials", {

  out <- parse_names(c(
    "Smith, J-F X.",
    "Smith, J. F. X."
  ))

  expect_equal(
    out$first_initials_explicit,
    c("J F X", "J F X")
  )

  expect_identical(
    unname(unclass(out$first_initials_explicit_tokens)),
    list(
      c("J-F", "X"),
      c("J", "F", "X")
    )
  )
})


test_that("complete given-name components preserve hyphenated names", {
  out <- parse_names(c(
    "Smith, Jean-François Paul",
    "Smith, Jean François Paul",
    "Smith, Jean-Pierre-René-Paul",
    "Smith, J. F."
  ))

  expect_identical(
    out$first_names_components[[1]],
    list(c("Jean", "François"), "Paul")
  )

  expect_identical(
    out$first_names_components[[2]],
    list("Jean", "François", "Paul")
  )

  expect_identical(
    out$first_names_components[[3]],
    list(c("Jean", "Pierre", "René", "Paul"))
  )

  expect_identical(
    out$first_names_components[[4]],
    list()
  )
})


test_that("given-name list columns preserve their structure", {
  out <- parse_names(c(
    "Smith, Jean-Pierre",
    NA_character_,
    "",
    "Jones, J-F X."
  ))

  expect_s3_class(out$first_names_components, "AsIs")
  expect_s3_class(out$first_names_norm, "AsIs")
  expect_s3_class(out$first_initials_explicit_tokens, "AsIs")

  expect_identical(out$first_names_components[[2]], list())
  expect_identical(out$first_names_components[[3]], list())
  expect_identical(out$first_names_components[[4]], list())

  expect_identical(
    out$first_initials_explicit_tokens[[4]],
    c("J-F", "X")
  )
})


test_that("empty input returns correctly typed list columns", {
  out <- parse_names(character())

  expect_equal(nrow(out), 0L)
  expect_s3_class(out$first_names_components, "AsIs")
  expect_length(out$first_names_components, 0L)
})

# initials
test_that("explicit initials are case-insensitive", {
  x <- parse_names(c(
    "Smith, J-F",
    "Smith, j-f",
    "Smith, J-f",
    "Smith, j.-f.",
    "Smith, JP",
    "Smith, jp"
  ))

  expect_equal(
    x$first_initials_explicit,
    rep("J F", 4L) |> c("J P", "J P")
  )

  expect_equal(
    x$first_initials_explicit_norm,
    c(rep("j f", 4L), rep("j p", 2L))
  )
})

# initialsorder
test_that("surname-first detection accepts lowercase initials", {
  x <- parse_names(c(
    "Smith J-F",
    "Smith j-f",
    "Smith J. F.",
    "Smith j. f."
  ))

  expect_equal(
    x$parse_scenario,
    rep("surname_first_initials", 4L)
  )

  expect_equal(
    x$last,
    rep("Smith", 4L)
  )
})
test_that("malformed names never fail and keep one row per input", {
  weird <- c(NA, "", " ", ",", ",,,", "(", "()", ")(", "'", "O'", "-", "- -", ".", "..",
             "Jean-", "-Jean", "Dupont,", ",Dupont", "Jr", "III", "de", "van der",
             "1234", "\\", "[", "$", "\U0001F600", "\u5f20\u4f1f", "Smith\t\nJohn",
             strrep("Abcdef ", 500))

  for (mode in c("auto", "always", "never")) {
    out <- parse_names(weird, surname_first = mode)
    expect_identical(nrow(out), length(weird))
    expect_identical(out$original, weird)
  }
  expect_identical(nrow(parse_names(character())), 0L)
  expect_true(all(is.na(parse_names(c(NA, "", " "))$last)))
})

test_that("normalized columns are transliterated once per distinct value", {
  x <- rep(c("\u00c9lo\u00efse \u0141ukasz", "Zo\u00eb M\u00fcller"), 3)
  out <- parse_names(x)

  expect_identical(out$first_norm, rep(c("eloise", "zoe"), 3))
  expect_identical(out$last_norm, rep(c("lukasz", "muller"), 3))
  expect_identical(.normalize_name(c(NA, "\u00c9", "\u00c9", "")), c(NA, "e", "e", ""))
  expect_identical(.normalize_name(character()), character())
})
