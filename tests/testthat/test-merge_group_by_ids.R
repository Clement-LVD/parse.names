test_that("identity evidence merges author groups", {

  x <- data.frame(
    auth = c(10L, 20L, 30L, 40L),
    orcid = c("A", "A", NA, NA),
    openalex = c(NA, "W1", "W1", NA)
  )

  out <- merge_group_by_ids(
    x,
    author_id_col = "auth",
    proof_of_identity_cols = c("orcid", "openalex")
  )

  expect_identical(out$auth, c(10L, 10L, 10L, 40L))
})


test_that("identity evidence is transitive across columns", {

  x <- data.frame(
    auth = c(10L, 20L, 30L, 40L, 50L),
    id_a = c("A", "A", NA, NA, NA),
    id_b = c(NA, "B", "B", NA, NA),
    id_c = c(NA, NA, "C", "C", NA)
  )

  out <- merge_group_by_ids(
    x,
    author_id_col = "auth",
    proof_of_identity_cols = c("id_a", "id_b", "id_c")
  )

  expect_identical(out$auth, c(10L, 10L, 10L, 10L, 50L))
})


test_that("values are compared only within the same column", {

  x <- data.frame(
    auth = c(10L, 20L),
    orcid = c("A", NA),
    openalex = c(NA, "A")
  )

  out <- merge_group_by_ids(
    x,
    author_id_col = "auth",
    proof_of_identity_cols = c("orcid", "openalex")
  )

  expect_identical(out$auth, c(10L, 20L))
})


test_that("missing and empty identity values are ignored", {

  x <- data.frame(
    auth = c(10L, 20L, 30L, 40L, 50L),
    id = c(NA, NA, "", "   ", "A")
  )

  out <- merge_group_by_ids(
    x,
    author_id_col = "auth",
    proof_of_identity_cols = "id"
  )

  expect_identical(out$auth, x$auth)
})


test_that("identity values are compared exactly", {

  x <- data.frame(
    auth = c(10L, 20L, 30L, 40L),
    id = c("ABC", "abc", " ABC", "ABC ")
  )

  out <- merge_group_by_ids(
    x,
    author_id_col = "auth",
    proof_of_identity_cols = "id"
  )

  expect_identical(out$auth, c(10L, 20L, 30L, 40L))
})


test_that("repeated occurrences of an author ID are handled once", {

  x <- data.frame(
    auth = c(10L, 10L, 20L, 20L, 30L),
    id = c("A", "A", "A", "A", NA)
  )

  out <- merge_group_by_ids(
    x,
    author_id_col = "auth",
    proof_of_identity_cols = "id"
  )

  expect_identical(out$auth, c(10L, 10L, 10L, 10L, 30L))
})


test_that("the first existing author ID is retained after merging", {

  x <- data.frame(
    auth = c(30L, 10L, 20L),
    id = c("A", "A", "A")
  )

  out <- merge_group_by_ids(
    x,
    author_id_col = "auth",
    proof_of_identity_cols = "id"
  )

  expect_identical(out$auth, c(30L, 30L, 30L))
})


test_that("factor identity columns are supported", {

  x <- data.frame(
    auth = c(10L, 20L, 30L),
    id = factor(c("A", "A", NA))
  )

  out <- merge_group_by_ids(
    x,
    author_id_col = "auth",
    proof_of_identity_cols = "id"
  )

  expect_identical(out$auth, c(10L, 10L, 30L))
})


test_that("factor author IDs retain their class", {

  x <- data.frame(
    auth = factor(c("A", "B", "C")),
    id = c("X", "X", NA)
  )

  out <- merge_group_by_ids(
    x,
    author_id_col = "auth",
    proof_of_identity_cols = "id"
  )

expect_identical(
  droplevels(out$auth),
  factor(c("A", "A", "C"))
)
})


test_that("no second pass returns the original data unchanged", {

  x <- data.frame(
    auth = c(10L, 20L),
    id = c("A", "A")
  )

  expect_identical(
    merge_group_by_ids(x, "auth"),
    x
  )

  expect_identical(
    merge_group_by_ids(x, "auth", character()),
    x
  )
})


test_that("a single existing author group requires no merging", {

  x <- data.frame(
    auth = c(10L, 10L, 10L),
    id = c("A", "B", "C")
  )

  out <- merge_group_by_ids(
    x,
    author_id_col = "auth",
    proof_of_identity_cols = "id"
  )

  expect_identical(out, x)
})


test_that("row order and other columns are preserved", {

  x <- data.frame(
    auth = c(10L, 20L, 30L),
    id = c("A", "A", NA),
    author_name = c("John Smith", "J. Smith", "Jane Doe"),
    year = c(2000L, 2001L, 2002L)
  )

  out <- merge_group_by_ids(
    x,
    author_id_col = "auth",
    proof_of_identity_cols = "id"
  )

  expect_identical(out$auth, c(10L, 10L, 30L))
  expect_identical(out$author_name, x$author_name)
  expect_identical(out$year, x$year)
  expect_identical(row.names(out), row.names(x))
})


test_that("invalid author ID columns are rejected", {

  x <- data.frame(
    auth = c(10L, NA_integer_),
    id = c("A", "A")
  )

  expect_error(
    merge_group_by_ids(x, "missing", "id"),
    "author_id_col"
  )

  expect_error(
    merge_group_by_ids(x, "auth", "id"),
    "missing or empty IDs"
  )
})


test_that("invalid identity column specifications are rejected", {

  x <- data.frame(
    auth = c(10L, 20L),
    id = c("A", "A")
  )

  expect_error(
    merge_group_by_ids(x, "auth", "missing"),
    "proof_of_identity_cols"
  )

  expect_error(
    merge_group_by_ids(x, "auth", c("id", "id")),
    "proof_of_identity_cols"
  )

  expect_error(
    merge_group_by_ids(x, "auth", NA_character_),
    "proof_of_identity_cols"
  )

  expect_error(
    merge_group_by_ids(x, "auth", "auth"),
    "cannot be used as identity evidence"
  )
})


test_that("non-atomic identity columns are rejected", {

  x <- data.frame(auth = c(10L, 20L))
  x$id <- I(list("A", "A"))

  expect_error(
    merge_group_by_ids(x, "auth", "id"),
    "atomic vectors"
  )
})