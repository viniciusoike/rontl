crashes <- "dprf_acidenterodoviafederal"

test_that("tbr_download() saves the bulk file under the dataset's name", {
  log <- local_bulk_server()
  dir <- withr::local_tempdir()
  path <- suppressMessages(tbr_download(crashes, dir = dir))
  expect_equal(path, file.path(dir, "dprf_acidenterodoviafederal.csv"))
  expect_equal(readLines(path), c("a;b", "1;2"))
  expect_equal(
    log$urls,
    "https://ontl-apim.infrasa.gov.br/repositorio/apim/128.csv"
  )
  # No partial files left behind.
  expect_equal(list.files(dir), basename(path))
})

test_that("tbr_download() creates the folder", {
  local_bulk_server()
  dir <- file.path(withr::local_tempdir(), "a", "b")
  path <- suppressMessages(tbr_download(crashes, dir = dir))
  expect_true(file.exists(path))
})

test_that("tbr_download() uses the transportebr.cache_dir option by default", {
  local_bulk_server()
  dir <- withr::local_tempdir()
  withr::local_options(transportebr.cache_dir = dir)
  path <- suppressMessages(tbr_download(crashes))
  expect_equal(path, file.path(dir, "dprf_acidenterodoviafederal.csv"))
})

test_that("tbr_download() reuses a file without any request", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "dprf_acidenterodoviafederal.csv")
  writeLines("old", path)
  httr2::local_mocked_responses(function(req) stop("unexpected request"))
  expect_message(found <- tbr_download(crashes, dir = dir), "overwrite")
  expect_equal(found, path)
  expect_equal(readLines(path), "old")
})

test_that("tbr_download(overwrite = TRUE) replaces the file", {
  local_bulk_server()
  dir <- withr::local_tempdir()
  path <- file.path(dir, "dprf_acidenterodoviafederal.csv")
  writeLines("old", path)
  suppressMessages(tbr_download(crashes, dir = dir, overwrite = TRUE))
  expect_equal(readLines(path), c("a;b", "1;2"))
})

test_that("a failed download keeps the old file and leaves no partial file", {
  local_bulk_server(body = "<html></html>", status = 404, type = "text/html")
  dir <- withr::local_tempdir()
  path <- file.path(dir, "dprf_acidenterodoviafederal.csv")
  writeLines("old", path)
  expect_error(
    suppressMessages(tbr_download(crashes, dir = dir, overwrite = TRUE)),
    class = "transportebr_error_not_found"
  )
  expect_equal(list.files(dir), basename(path))
  expect_equal(readLines(path), "old")
})

test_that("an incomplete response never replaces a saved file", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "dprf_acidenterodoviafederal.csv")
  writeLines("old", path)
  incomplete <- list(
    partial = list(body = "a;b\r\n", status = 206),
    no_content = list(body = "", status = 204),
    empty = list(body = "", status = 200)
  )
  for (response in incomplete) {
    local_bulk_server(body = response$body, status = response$status)
    expect_error(
      suppressMessages(tbr_download(crashes, dir = dir, overwrite = TRUE)),
      class = "transportebr_error_response"
    )
    expect_equal(readLines(path), "old")
  }
})

test_that("a file that is not a ZIP is not saved as one", {
  local_bulk_server(body = "PK, but not really", bulk_file = "128.zip")
  dir <- withr::local_tempdir()
  expect_error(
    suppressMessages(tbr_download(crashes, dir = dir)),
    class = "transportebr_error_response"
  )
  expect_length(list.files(dir), 0)
})

test_that("a new file replaces one saved with another extension", {
  local_bulk_server()
  dir <- withr::local_tempdir()
  zip <- file.path(dir, "dprf_acidenterodoviafederal.zip")
  writeLines("old", zip)
  path <- suppressMessages(tbr_download(crashes, dir = dir, overwrite = TRUE))
  expect_equal(list.files(dir), basename(path))
  expect_equal(suppressMessages(tbr_download(crashes, dir = dir)), path)
})

test_that("a refresh warns when the old file cannot be deleted", {
  local_bulk_server()
  local_mocked_bindings(remove_files = \(paths) rep(FALSE, length(paths)))
  dir <- withr::local_tempdir()
  zip <- file.path(dir, "dprf_acidenterodoviafederal.zip")
  writeLines("old", zip)
  expect_warning(
    path <- suppressMessages(tbr_download(
      crashes,
      dir = dir,
      overwrite = TRUE
    )),
    "dprf_acidenterodoviafederal.zip",
    class = "transportebr_warning_old_file"
  )
  expect_equal(readLines(path), c("a;b", "1;2"))
})

test_that("the newest file wins when both extensions are present", {
  # An old file can survive a refresh, for example while a program holds it.
  dir <- withr::local_tempdir()
  csv <- file.path(dir, "dprf_acidenterodoviafederal.csv")
  zip <- file.path(dir, "dprf_acidenterodoviafederal.zip")
  file.create(csv, zip)
  now <- Sys.time()
  Sys.setFileTime(csv, now - 3600)
  Sys.setFileTime(zip, now)
  expect_equal(suppressMessages(tbr_download(crashes, dir = dir)), zip)
  Sys.setFileTime(zip, now - 7200)
  expect_equal(suppressMessages(tbr_download(crashes, dir = dir)), csv)
})

test_that("a folder with the file's name is not taken for the file", {
  local_bulk_server()
  dir <- withr::local_tempdir()
  dir.create(file.path(dir, "dprf_acidenterodoviafederal.zip"))
  path <- suppressMessages(tbr_download(crashes, dir = dir))
  expect_equal(readLines(path), c("a;b", "1;2"))
})

test_that("tbr_download() refuses a web page in place of a file", {
  local_bulk_server(body = "<html></html>", type = "text/html; charset=UTF-8")
  dir <- withr::local_tempdir()
  expect_error(
    suppressMessages(tbr_download(crashes, dir = dir)),
    class = "transportebr_error_response"
  )
  expect_length(list.files(dir), 0)
})

test_that("tbr_download() explains when a dataset has no bulk file", {
  local_bulk_server()
  cnd <- expect_error(
    tbr_download("antt_pracaspedagio", dir = withr::local_tempdir()),
    class = "transportebr_error_no_bulk_file"
  )
  expect_match(conditionMessage(cnd), "tbr_get")
})

test_that("tbr_download() names a dataset that does not exist", {
  local_bulk_server()
  cnd <- expect_error(
    tbr_download("nao_existe", dir = withr::local_tempdir()),
    "nao_existe",
    class = "transportebr_error_not_found"
  )
  # The slug is not in the catalog, so the hint about listed datasets is wrong.
  expect_no_match(conditionMessage(cnd), "listed in the catalog")
})

test_that("tbr_download() checks its arguments", {
  expect_error(tbr_download("a/b"), "slug")
  expect_error(tbr_download(crashes, dir = 1), "dir")
  expect_error(tbr_download(crashes, overwrite = "yes"), "overwrite")
})
