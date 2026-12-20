
test_that("cleaning preserves vector length and names", {

  x <- c(
    first = "  Smith, John  ",
    second = "Van Der Berg, Jan",
    third = NA_character_
  )

  out <- clean_names(x)

  expect_type(out, "character")
  expect_length(out, length(x))
  expect_identical(names(out), names(x))

  expect_identical(
    out,
    c(
      first = "Smith, John",
      second = "Van Der Berg, Jan",
      third = NA_character_
    )
  )
})


test_that("cleaning handles empty and missing inputs", {

  expect_identical(
    clean_names(character()),
    character()
  )

  expect_identical(
    clean_names(c(NA_character_, NA_character_)),
    c(NA_character_, NA_character_)
  )

  expect_identical(
    clean_names(c("", "   ", NA_character_)),
    c("", "", NA_character_)
  )
})


test_that("consecutive whitespace is normalized", {

  x <- c(
    "  John   Smith  ",
    "Jan\tvan\tder\tBerg",
    "Ana\nMaria   Garcia"
  )

  expect_identical(
    clean_names(x),
    c(
      "John Smith",
      "Jan van der Berg",
      "Ana Maria Garcia"
    )
  )
})


test_that("Unicode whitespace is normalized", {

  x <- c(
    "Jan\u00A0van\u00A0der\u00A0Berg",
    "Ana\u2003Maria\u2003Garcia",
    "John\u202FSmith"
  )

  expect_identical(
    clean_names(x),
    c(
      "Jan van der Berg",
      "Ana Maria Garcia",
      "John Smith"
    )
  )
})


test_that("typographic dashes are normalized", {

  x <- c(
    "Smith\u2010Jones",
    "Smith\u2011Jones",
    "Smith\u2013Jones",
    "Smith\u2014Jones",
    "Smith\u2015Jones"
  )

  expect_identical(
    clean_names(x),
    rep("Smith-Jones", length(x))
  )
})


test_that("parenthetical content is removed", {

  x <- c(
    "Smith, John (ORCID: 1234)",
    "Saqr (verified), Mohammed",
    "Garcia (note) Marquez, Gabriel"
  )

  expect_identical(
    clean_names(x),
    c(
      "Smith, John",
      "Saqr, Mohammed",
      "Garcia Marquez, Gabriel"
    )
  )
})


test_that("nested parentheses are removed", {

  x <- c(
    "Smith (note (verified)), John",
    "Saqr (A (B (C))), Mohammed"
  )

  expect_identical(
    clean_names(x),
    c( "Smith, John", "Saqr, Mohammed")
  )
})

test_that("spaces before punctuation are removed", {

  x <- c(
    "Smith , John",
    "Smith .",
    "Smith ; John",
    "Smith : John"
  )

  expect_identical(
    clean_names(x),
    c(
      "Smith, John",
      "Smith.",
      "Smith; John",
      "Smith: John"
    )
  )
})

test_that("cleaning preserves names on a single-element vector", {

  x <- c(author = "  John Smith  ")

  expect_identical(
    clean_names(x),
    c(author = "John Smith")
  )
})

test_that("meaningful punctuation and capitalization are preserved", {

  x <- c(
    "J.P. Smith",
    "D'Arcy",
    "Smith-Jones",
    "Smith, John Jr.",
    "VAN DER BERG"
  )

  expect_identical(
    clean_names(x),
    x
  )
})


test_that("accents are preserved", {

  x <- c(
    "García Márquez",
    "François Dupont",
    "José da Silva"
  )

  expect_identical(
    clean_names(x),
    x
  )
})


test_that("invalid input is rejected", {

  expect_error(
    clean_names(123),
    "`x` must be a character vector."
  )

  expect_error(
    clean_names(factor("Smith")),
    "`x` must be a character vector."
  )

})
test_that("unbalanced parentheses are preserved", {

  x <- c(
    "Smith (John",
    "Smith John)",
    "Smith (John"
  )

  expect_identical(
    clean_names(x),
    x
  )
})

test_that("spaces before punctuation are removed after cleaning", {

  x <- c(
    "Smith (note), John",
    "Smith (note).",
    "Smith (note): John"
  )

  expect_identical(
    clean_names(x),
    c(
      "Smith, John",
      "Smith.",
      "Smith: John"
    )
  )
})

test_that("typographic apostrophes are normalized", {

  x <- c(
    "O\u2019Connor",
    "O\u2018Connor",
    "O\u201BCONNOR",
    "O\u02BCCONNOR",
    "O\uFF07Connor"
  )

  expect_identical(
    clean_names(x),
    c(
      "O'Connor",
      "O'Connor",
      "O'CONNOR",
      "O'CONNOR",
      "O'Connor"
    )
  )
})

test_that("strings that are not valid UTF-8 are read as Latin-1", {
  bytes <- rawToChar(as.raw(c(0x4a, 0x6f, 0x73, 0xe9, 0x20, 0x44)))   # "Jos\xe9 D" in Latin-1

  expect_identical(clean_names(bytes), "Jos\u00e9 D")
  expect_identical(parse_names(bytes)$last, "Jos\u00e9")
  expect_identical(clean_names(c(a = bytes, b = NA)), c(a = "Jos\u00e9 D", b = NA_character_))
})
