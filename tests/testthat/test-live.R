# These tests warn when the undocumented API changes shape.

test_that("live: the catalog still lists datasets", {
  skip_if_not_live()
  catalog <- tbr_catalog()
  expect_gt(nrow(catalog), 200)
  expect_false(anyNA(catalog$slug))
  crashes <- catalog[catalog$slug == "dprf_acidenterodoviafederal", ]
  expect_equal(crashes$bulk_file, "128.csv")
})

test_that("live: the metadata still declares SQL types", {
  skip_if_not_live()
  meta <- tbr_meta("dprf_acidenterodoviafederal")
  expect_true(all(c("int_ano", "vhr_uf", "vhr_rodovia") %in% meta$column))
  expect_equal(meta$type[meta$column == "int_ano"], "integer")
  # A type outside this list would come back unparsed.
  expect_true(all(meta$type %in% names(type_parsers)))
})

test_that("live: filters, lists of values and sorting still work", {
  skip_if_not_live()
  rows <- suppressMessages(tbr_get(
    "dprf_acidenterodoviafederal",
    int_ano = 2024:2025,
    vhr_uf = "AC",
    max_rows = 1000
  ))
  expect_setequal(rows$int_ano, 2024:2025)
  expect_setequal(rows$vhr_uf, "AC")
  id <- rows$int_idaacidenterodoviafederal
  expect_false(is.unsorted(id, strictly = TRUE))
})

test_that("live: the server still refuses queries without a filter", {
  skip_if_not_live()
  expect_error(
    tbr_get("dprf_acidenterodoviafederal"),
    class = "transportebr_error_filter_required"
  )
})

test_that("live: a small bulk file downloads and reads", {
  skip_if_not_live()
  skip_if_not_installed("readr")
  # 1 MB, the smallest file in the catalog.
  path <- suppressMessages(tbr_download(
    "antaq_cargaconteinerizada",
    dir = withr::local_tempdir()
  ))
  rows <- tbr_read_bulk(path)
  expect_gt(nrow(rows), 1000)
  expect_type(rows$Ano, "double")
  expect_type(rows[["Peso Carga Conteinerizada"]], "double")
})
