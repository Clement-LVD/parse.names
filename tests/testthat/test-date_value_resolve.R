test_that(".date_value_resolve handles Date and POSIXt values", {
  x <- as.Date(c("2020-01-01", "2022-06-15", NA))

  expect_equal(
    .date_value_resolve(x),
    as.numeric(x)
  )

  x <- as.POSIXct(
    c("2020-01-01", "2022-06-15", NA),
    tz = "UTC"
  )

  expect_equal(
    .date_value_resolve(x),
    as.numeric(as.Date(x))
  )
})


test_that(".date_value_resolve handles numeric years", {
  x <- c(2020, 2022, NA, "2021")

  expect_equal(
    .date_value_resolve(x),
    c(2020, 2022, NA, 2021)
  )
})

test_that(".date_value_resolve handles date strings", {
  x <- c(
    "2020-01-01",
    "2022-06-15",
    "invalid",
    "",
    NA_character_
  )

  expect_equal(
    .date_value_resolve(x),
    c(
      as.numeric(as.Date("2020-01-01")),
      as.numeric(as.Date("2022-06-15")),
      NA_real_,
      NA_real_,
      NA_real_
    )
  )
})