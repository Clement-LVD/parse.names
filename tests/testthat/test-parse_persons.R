# to add => parse_names(c("Van der Berg John", "John Van der Berg",
#  "Van der Berg J.","J. Van der Berg",  "J Van der Berg"))


test_that("parse_persons detects leading surname particles", {

  x <- c(
    "Van der Berg Jean",
    "Van den Berg Jean",
    "De la Cruz Jean",
    "De Vries Jean",
    "Le Goia Jean",
    "Del Toro Jean",
    "Della Rovere Jean",
    "de Martin Jean",
    "O'Connor Jean"
  )

  out <- parse_names(x)

  expect_equal(
    out$first,
    rep("Jean", length(x))
  )

  expect_equal(
    out$particle,
    c(
      "Van der",
      "Van den",
      "De la",
      "De",
      "Le",
      "Del",
      "Della",
      "de",
      "O'"
    )
  )

  expect_equal(
  out$last,
  c(
    "Van der Berg",
    "Van den Berg",
    "De la Cruz",
    "De Vries",
    "Le Goia",
    "Del Toro",
    "Della Rovere",
    "de Martin",
    "O' Connor"
  )
)

expect_equal(
  out$last_core,
  c(
    "Berg", "Berg", "Cruz", "Vries", "Goia",
    "Toro", "Rovere", "Martin", "Connor"
  )
)
})

# particle detection as an indice of last name :
test_that("parse_persons detects name order with leading surname particles", {

  x <- c(
    "Van der Berg John",
    "John Van der Berg",
    "Van der Berg J.",
    "J. Van der Berg",
    "J Van der Berg"
  )

  out <- parse_names(x)

  expect_equal(
    out$first,
    c("John", "John", "J", "J", "J")
  )

  expect_equal(
    out$particle,
    rep("Van der", 5)
  )

 expect_equal(
  out$last,
  rep("Van der Berg", 5)
)

expect_equal(
  out$last_core,
  rep("Berg", 5)
)
})


test_that("parse_persons preserves given-first particle parsing", {

  x <- c(
    "Jean Van der Berg",
    "Jean Van den Berg",
    "Jean De la Cruz",
    "Jean De Vries",
    "Jean Le Goia",
    "Jean Del Toro",
    "Jean Della Rovere",
    "Jean de Martin",
    "Jean O'Connor"
  )

  out <- parse_names(x)

  expect_equal(out$first, rep("Jean", length(x)))

  expect_equal(
    out$particle,
    c(
      "Van der",
      "Van den",
      "De la",
      "De",
      "Le",
      "Del",
      "Della",
      "de",
      "O'"
    )
  )
  expect_equal(
  out$last,
  c(
    "Van der Berg",
    "Van den Berg",
    "De la Cruz",
    "De Vries",
    "Le Goia",
    "Del Toro",
    "Della Rovere",
    "de Martin",
    "O' Connor"
  )
)
})

test_that("basic author name parsing works", {
  x <- .parse_persons(c(
      "John Smith",
      "Smith J",
      "Smith J P",
      "Smith, John A.",
      "Jean de Gaulle",
      "Jean van der Berg",
      "O'Connor, John",
      "D'Arcy, Jean Pierre",
      "Smith, John, Jr.",
      "Cher"
    ))

  expect_equal(
    x$first,
    c(
      "John", "J", "J P", "John A",
      "Jean", "Jean", "John", "Jean Pierre",
      "John", NA_character_
    )
  )

  expect_equal(
    x$particle,
    c(
      NA, NA, NA, NA, "de", "van der",
      "O'", "D'", NA, NA
    )
  )

  expect_equal(
  x$last,
  c(
    "Smith", "Smith", "Smith", "Smith",
    "de Gaulle", "van der Berg", "O' Connor",
    "D' Arcy", "Smith", "Cher"
  )
)

expect_equal(
  x$last_core,
  c(
    "Smith", "Smith", "Smith", "Smith",
    "Gaulle", "Berg", "Connor",
    "Arcy", "Smith", "Cher"
  )
) 

  expect_equal(
    x$suffix,
    c(NA, NA, NA, NA, NA, NA, NA, NA, "Jr", NA)
  )
})


test_that("parse_persons handles comma-separated names", {

  x <- c(
    "Smith, John",
    "de la Fontaine, Jean",
    "van der Berg, Jan",
    "t'Hart, P.",
    "O'Connor, Patrick"
  )

  out <- parse_names(x)

expect_equal(out$first, c(
  "John", "Jean", "Jan", "P", "Patrick"
))

  expect_equal(out$particle, c(
    NA, "de la", "van der", "t'", "O'"
  ))

  expect_equal(
  out$last,
  c(
    "Smith",
    "de la Fontaine",
    "van der Berg",
    "t' Hart",
    "O' Connor"
  )
)

expect_equal(
  out$last_core,
  c("Smith", "Fontaine", "Berg", "Hart", "Connor")
)
})


test_that("parse_persons detects particles in given-first names", {

  x <- c(
    "Jean de Gaulle",
    "Jean de la Fontaine",
    "Luciana de Oliveira Pereira",
    "Luciana de Oliveira Pereira de Gaulle",
    "Jean van der Berg"
  )

  out <- parse_names(x)

  expect_equal(out$first, c(
    "Jean", "Jean", "Luciana", "Luciana", "Jean"
  ))

  expect_equal(out$particle, c(
    "de", "de la", "de", "de", "van der"
  ))

  expect_equal(out$last, c(
  "de Gaulle",
  "de la Fontaine",
  "de Oliveira Pereira",
  "de Oliveira Pereira de Gaulle",
  "van der Berg"
))

expect_equal(out$last_core, c(
  "Gaulle",
  "Fontaine",
  "Oliveira Pereira",
  "Oliveira Pereira de Gaulle",
  "Berg"
))
})


test_that("parse_persons handles particle capitalization", {

  x <- c(
    "Jean de Gaulle",
    "Jean De Gaulle",
    "Jean DE Gaulle",
    "Jean VAN der Berg"
  )

  out <- parse_names(x)

  expect_equal(out$particle, c(
    "de", "De", "DE", "VAN der"
  ))

  expect_equal(out$last, c(
  "de Gaulle",
  "De Gaulle",
  "DE Gaulle",
  "VAN der Berg"
))

expect_equal(out$last_core, c(
  "Gaulle", "Gaulle", "Gaulle", "Berg"
))
})


test_that("parse_persons handles surname-first names without commas", {

  out <- parse_names(
    c("WANG Y", "Smith J", "van der Berg J"),
    surname_first = "auto"
  )

  expect_equal(out$first, c("Y", "J", "J"))

  expect_equal(out$particle, c(
    NA, NA, "van der"
  ))

  expect_equal(out$last, c(
  "WANG", "Smith", "van der Berg"
))

expect_equal(out$last_core, c(
  "WANG", "Smith", "Berg"
))
})


test_that("parse_persons handles suffixes", {

  out <- parse_names(c(
    "Smith, John Jr.",
    "John Smith Jr.",
    "Smith Jr., John"
  ))

  expect_equal(out$suffix, c("Jr", "Jr", "Jr"))

  expect_equal(out$first, c(
    "John", "John", "John"
  ))
})


test_that("parse_persons preserves given tokens and groups", {

  p <- c(
    "Jean-Pierre René Smith",
    "Smith, John A.",
    "WANG Y"
  )

  parsed <- .parse_persons(p)

 expect_equal(
  parsed$given_tokens,
  c("Jean-Pierre", "René", "John", "A", "Y")
  )

  expect_equal(
    parsed$given_groups,
    c(1L, 1L, 2L, 2L, 3L)
  )
  expect_equal(
  parsed$given_initials,
  c(FALSE, FALSE, FALSE, TRUE, TRUE)
)
})


test_that("parse_persons handles empty input", {

  out <- .parse_persons(
    character(),
    logical()
  )
  expect_identical(out$given_initials, logical())
  expect_identical(out$first, character())
  expect_identical(out$last, character())
  expect_identical(out$last_core, character())
  expect_identical(out$particle, character())
  expect_identical(out$suffix, character())
  expect_identical(out$given_tokens, character())
  expect_identical(out$given_groups, integer())
})

