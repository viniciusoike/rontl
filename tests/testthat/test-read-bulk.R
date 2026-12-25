test_that("ontl_read_bulk() reads accents, numbers and missing values", {
  skip_if_not_installed("readr")
  path <- withr::local_tempfile(fileext = ".csv")
  write_bulk_csv(bulk_crashes, path)
  rows <- ontl_read_bulk(path)

  expect_s3_class(rows, "tbl_df")
  expect_equal(dim(rows), c(2, 8))
  expect_equal(names(rows)[8], "Nome do munic\u00edpio")
  expect_equal(rows[["Dia da semana"]], c("S\u00e1bado", "Sexta-Feira"))
  expect_identical(rows$Ano, c(2012, 2007))
  expect_identical(rows$KM, c(0, 104.2))
  expect_identical(rows[["Nome do munic\u00edpio"]], c(NA, "S\u00e3o Paulo"))
  # Dates stay as text: their format changes from file to file.
  expect_type(rows[["Data inversa"]], "character")
})

test_that("ontl_read_bulk() reads the CSV inside a ZIP", {
  skip_if_not_installed("readr")
  skip_if(Sys.which("zip") == "", "no zip program")
  dir <- withr::local_tempdir()
  write_bulk_csv(bulk_crashes, file.path(dir, "128.csv"))
  withr::with_dir(dir, utils::zip("128.zip", "128.csv", flags = "-q"))
  expect_equal(
    ontl_read_bulk(file.path(dir, "128.zip")),
    ontl_read_bulk(file.path(dir, "128.csv"))
  )
})

test_that("ontl_read_bulk() reads characters outside Latin-1", {
  skip_if_not_installed("readr")
  path <- withr::local_tempfile(fileext = ".csv")
  write_bulk_csv(c("Terminal;Ano", "TECON \u2013 Ber\u00e7o 3;2010"), path)
  expect_equal(ontl_read_bulk(path)$Terminal, "TECON \u2013 Ber\u00e7o 3")
})

test_that("ontl_read_bulk() keeps quoted semicolons and trims padding", {
  skip_if_not_installed("readr")
  path <- withr::local_tempfile(fileext = ".csv")
  write_bulk_csv(
    c("Produto;Trecho ;Ano", "\"Tecidos; artigos\";BR-393/RJ     ;2010"),
    path
  )
  rows <- ontl_read_bulk(path)
  expect_named(rows, c("Produto", "Trecho", "Ano"))
  expect_equal(rows$Produto, "Tecidos; artigos")
  expect_equal(rows$Trecho, "BR-393/RJ")
})

test_that("ontl_read_bulk() stops at n_max rows", {
  skip_if_not_installed("readr")
  path <- withr::local_tempfile(fileext = ".csv")
  write_bulk_csv(bulk_crashes, path)
  expect_equal(nrow(ontl_read_bulk(path, n_max = 1)), 1)
})

test_that("ontl_read_bulk() keeps the report of malformed lines", {
  skip_if_not_installed("readr")
  path <- withr::local_tempfile(fileext = ".csv")
  write_bulk_csv(c("a;b;c", "1;2;3", "1;2;3;4"), path)
  expect_warning(rows <- ontl_read_bulk(path), "problems")
  problems <- readr::problems(rows)
  expect_equal(nrow(problems), 1)
  expect_equal(problems$row, 3)
})

test_that("ontl_read_bulk() checks its arguments", {
  expect_error(ontl_read_bulk("nao_existe.csv"), "path")
  expect_error(ontl_read_bulk(1), "path")
  path <- withr::local_tempfile(lines = "a;b")
  expect_error(ontl_read_bulk(path, n_max = 0), "n_max")
})

test_that("parse_text_number() detects the decimal mark of a column", {
  expect_identical(parse_text_number(c("1,47", "2", NA)), c(1.47, 2, NA))
  expect_identical(
    parse_text_number(c("0.0", "-23.5", "1.2E-4")),
    c(0, -23.5, 1.2e-4)
  )
  expect_identical(parse_text_number(c("-1", "116")), c(-1, 116))
  # A leading zero or another count of decimals settles the doubt.
  expect_identical(parse_text_number(c("0,293", "1,473")), c(0.293, 1.473))
  expect_identical(parse_text_number(c("1,4", "1,473")), c(1.4, 1.473))
  expect_identical(parse_text_number(c("0.0", "1.0E-4")), c(0, 1e-4))
})

test_that("parse_text_number() leaves ambiguous columns as text", {
  keep <- list(
    codes = c("0101", "8213"),
    mixed_marks = c("1,5", "1.5"),
    thousands = c("1.234.567", "2"),
    # Three decimals, or a thousands separator?
    maybe_thousands = c("1.234", "12.500", "7"),
    maybe_thousands_comma = c("1,234", "-5,000"),
    overflow = c("1.0E309", "1.0"),
    underflow = c("1.0E-400", "1.0"),
    long_ids = "12345678901234567",
    words = c("116", "BR-116"),
    empty = c(NA_character_, NA_character_)
  )
  for (x in keep) {
    expect_identical(parse_text_number(x), x)
  }
})
