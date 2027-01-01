test_that("parse_types() converts each SQL type the API uses", {
  # Values as they come out of the JSON parser: numeric arrives as text.
  dat <- data.frame(
    a = c(1L, NA),
    b = c(1, 3e9),
    c = c("42.0", NA),
    d = c(1.5, 2),
    e = c("x", NA),
    f = c("2007-01-31", NA),
    g = c("2021-03-25 09:05:04.107", NA),
    h = c("12:40:00", NA),
    i = c("texto", NA)
  )
  types <- c(
    a = "integer",
    b = "bigint",
    c = "numeric",
    d = "double precision",
    e = "character varying",
    f = "date",
    g = "timestamp without time zone",
    h = "time without time zone",
    i = "text"
  )
  out <- parse_types(dat, types)

  expect_identical(out$a, c(1L, NA))
  expect_identical(out$b, c(1, 3e9))
  expect_identical(out$c, c(42, NA))
  expect_identical(out$d, c(1.5, 2))
  expect_identical(out$e, c("x", NA))
  expect_identical(out$f, as.Date(c("2007-01-31", NA)))
  expect_s3_class(out$g, "POSIXct")
  expect_equal(format(out$g[1], "%Y-%m-%d %H:%M:%OS1"), "2021-03-25 09:05:04.1")
  expect_true(is.na(out$g[2]))
  expect_identical(out$h, c("12:40:00", NA))
  expect_identical(out$i, c("texto", NA))
})

test_that("parse_types() keeps the clock time in any session time zone", {
  # Midnight on this date did not exist in Sao Paulo (daylight saving time).
  withr::local_timezone("America/Sao_Paulo")
  dat <- data.frame(x = "2018-11-04 00:00:00")
  out <- parse_types(dat, c(x = "timestamp without time zone"))
  expect_equal(format(out$x, "%Y-%m-%d %H:%M"), "2018-11-04 00:00")
})

test_that("parse_types() gives all-null columns their declared type", {
  # The JSON parser returns logical NA for a column with only nulls.
  dat <- data.frame(x = c(NA, NA), y = c(NA, NA), z = c(NA, NA))
  out <- parse_types(
    dat,
    c(x = "integer", y = "character varying", z = "timestamp")
  )
  expect_identical(out$x, c(NA_integer_, NA_integer_))
  expect_identical(out$y, c(NA_character_, NA_character_))
  expect_s3_class(out$z, "POSIXct")
})

test_that("parse_types() keeps types when there are no rows", {
  types <- c(x = "integer", y = "date", z = "numeric")
  out <- parse_types(data.frame(), types)
  expect_named(out, c("x", "y", "z"))
  expect_equal(nrow(out), 0)
  expect_type(out$x, "integer")
  expect_s3_class(out$y, "Date")
  expect_type(out$z, "double")
})

test_that("parse_types() leaves columns of an unknown type alone", {
  dat <- data.frame(x = c(TRUE, FALSE))
  out <- parse_types(dat, c(x = "boolean"))
  expect_identical(out$x, c(TRUE, FALSE))
})

test_that("parse_types() keeps integers beyond R's integer range", {
  dat <- data.frame(x = c(1, 5e9))
  expect_identical(parse_types(dat, c(x = "integer"))$x, c(1, 5e9))
})

test_that("parse_types() warns when whole numbers lose digits", {
  # Beyond 2^53, neighbouring whole numbers become the same double.
  dat <- data.frame(id = c(1, 9007199254740992))
  expect_warning(
    parse_types(dat, c(id = "bigint")),
    "id",
    class = "transportebr_warning_precision"
  )
  expect_no_warning(parse_types(data.frame(id = 3e9), c(id = "bigint")))
})
