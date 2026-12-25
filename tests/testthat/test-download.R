crashes <- "dprf_acidenterodoviafederal"

test_that("ontl_download() saves the bulk file under the dataset's name", {
  log <- local_bulk_server()
  dir <- withr::local_tempdir()
  path <- suppressMessages(ontl_download(crashes, dir = dir))
  expect_equal(path, file.path(dir, "dprf_acidenterodoviafederal.csv"))
  expect_equal(readLines(path), c("a;b", "1;2"))
  expect_equal(
    log$urls,
    "https://ontl-apim.infrasa.gov.br/repositorio/apim/128.csv"
  )
  # No partial files left behind.
  expect_equal(list.files(dir), basename(path))
})

test_that("ontl_download() creates the folder", {
  local_bulk_server()
  dir <- file.path(withr::local_tempdir(), "a", "b")
  path <- suppressMessages(ontl_download(crashes, dir = dir))
  expect_true(file.exists(path))
})

test_that("ontl_download() uses the rontl.cache_dir option by default", {
  local_bulk_server()
  dir <- withr::local_tempdir()
  withr::local_options(rontl.cache_dir = dir)
  path <- suppressMessages(ontl_download(crashes))
  expect_equal(path, file.path(dir, "dprf_acidenterodoviafederal.csv"))
})

test_that("ontl_download() reuses a file without any request", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "dprf_acidenterodoviafederal.csv")
  writeLines("old", path)
  httr2::local_mocked_responses(function(req) stop("unexpected request"))
  expect_message(found <- ontl_download(crashes, dir = dir), "overwrite")
  expect_equal(found, path)
  expect_equal(readLines(path), "old")
})

test_that("ontl_download(overwrite = TRUE) replaces the file", {
  local_bulk_server()
  dir <- withr::local_tempdir()
  path <- file.path(dir, "dprf_acidenterodoviafederal.csv")
  writeLines("old", path)
  suppressMessages(ontl_download(crashes, dir = dir, overwrite = TRUE))
  expect_equal(readLines(path), c("a;b", "1;2"))
})

test_that("a failed download keeps the old file and leaves no partial file", {
  local_bulk_server(body = "<html></html>", status = 404, type = "text/html")
  dir <- withr::local_tempdir()
  path <- file.path(dir, "dprf_acidenterodoviafederal.csv")
  writeLines("old", path)
  expect_error(
    suppressMessages(ontl_download(crashes, dir = dir, overwrite = TRUE)),
    class = "rontl_error_not_found"
  )
  expect_equal(list.files(dir), basename(path))
  expect_equal(readLines(path), "old")
})

test_that("ontl_download() refuses a web page in place of a file", {
  local_bulk_server(body = "<html></html>", type = "text/html; charset=UTF-8")
  dir <- withr::local_tempdir()
  expect_error(
    suppressMessages(ontl_download(crashes, dir = dir)),
    class = "rontl_error_response"
  )
  expect_length(list.files(dir), 0)
})

test_that("ontl_download() explains when a dataset has no bulk file", {
  local_bulk_server()
  cnd <- expect_error(
    ontl_download("antt_pracaspedagio", dir = withr::local_tempdir()),
    class = "rontl_error_no_bulk_file"
  )
  expect_match(conditionMessage(cnd), "ontl_get")
})

test_that("ontl_download() names a dataset that does not exist", {
  local_bulk_server()
  expect_error(
    ontl_download("nao_existe", dir = withr::local_tempdir()),
    "nao_existe",
    class = "rontl_error_not_found"
  )
})

test_that("ontl_download() checks its arguments", {
  expect_error(ontl_download("a/b"), "slug")
  expect_error(ontl_download(crashes, dir = 1), "dir")
  expect_error(ontl_download(crashes, overwrite = "yes"), "overwrite")
})
