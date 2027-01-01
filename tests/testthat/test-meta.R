crashes <- "dprf_acidenterodoviafederal"

test_that("tbr_meta() describes each column", {
  with_mock_api(meta <- tbr_meta(crashes))
  expect_s3_class(meta, "tbl_df")
  expect_named(meta, c("column", "type", "sample"))
  expect_equal(nrow(meta), 38)

  uf <- meta[meta$column == "vhr_uf", ]
  expect_equal(uf$type, "character varying")
  expect_equal(uf$sample, "SI")
  date <- meta[meta$column == "dte_datainversa", ]
  expect_equal(date$type, "timestamp without time zone")
})

test_that("tbr_meta() marks columns with a null sample as missing", {
  with_mock_api(meta <- tbr_meta(crashes))
  expect_identical(meta$sample[meta$column == "int_mes"], NA_character_)
})

test_that("tbr_meta() names a dataset that does not exist", {
  with_mock_api({
    cnd <- expect_error(
      tbr_meta("nao_existe"),
      "nao_existe",
      class = "transportebr_error_not_found"
    )
  })
  expect_match(conditionMessage(cnd), "tbr_search")
  # The catalog lists some datasets that the server does not provide.
  expect_match(conditionMessage(cnd), "listed in the catalog but unavailable")
})

test_that("tbr_meta() rejects slugs that cannot be part of an address", {
  for (bad in list(1, "", NA_character_, "a/b", "a b", "a?b=1", c("a", "b"))) {
    expect_error(tbr_meta(bad), "slug")
  }
})

test_that("a meta response without column types gives a classed error", {
  local_response(
    headers = "Content-Type: application/json",
    body = charToRaw('{"schema":"x"}')
  )
  expect_error(tbr_meta(crashes), class = "transportebr_error_response")
})

test_that("tbr_meta() writes sample numbers in full", {
  local_response(
    headers = "Content-Type: application/json",
    body = charToRaw(paste0(
      '{"types":{"int_x":"integer","flt_y":"double precision"},',
      '"sample":{"int_x":100000,"flt_y":0.00001}}'
    ))
  )
  withr::local_options(OutDec = ",")
  expect_equal(tbr_meta("teste")$sample, c("100000", "0.00001"))
})

test_that("tbr_meta() shows sample text exactly as stored", {
  local_response(
    headers = "Content-Type: application/json",
    body = charToRaw(
      '{"types":{"a":"text","b":"text"},"sample":{"a":" abc ","b":""}}'
    )
  )
  expect_identical(tbr_meta("teste")$sample, c(" abc ", ""))
})

test_that("tbr_meta() writes sample numbers with all their digits", {
  local_response(
    headers = "Content-Type: application/json",
    body = charToRaw(paste0(
      '{"types":{"a":"double precision","b":"double precision"},',
      '"sample":{"a":0.12345678901234567,"b":104.2}}'
    ))
  )
  sample <- tbr_meta("teste")$sample
  # Compared through the JSON parser: R's own reading of a number this long
  # can differ in the last bit on some platforms.
  expect_identical(
    jsonlite::parse_json(sample[1]),
    jsonlite::parse_json("0.12345678901234567")
  )
  expect_equal(sample[2], "104.2")
})

test_that("metadata with a missing or malformed type gives a classed error", {
  for (types in c('{"x":null,"y":"integer"}', '{"x":["a","b"]}', '{"x":""}')) {
    local_response(
      headers = "Content-Type: application/json",
      body = charToRaw(paste0('{"types":', types, "}"))
    )
    expect_error(tbr_meta("teste"), class = "transportebr_error_response")
  }
})
