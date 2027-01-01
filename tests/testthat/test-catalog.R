# Expected values come from the fixture, a trimmed copy of the real tree.

test_that("ontl_catalog() returns one row per dataset in the tree", {
  with_mock_api(catalog <- ontl_catalog())
  expect_s3_class(catalog, "tbl_df")
  expect_named(
    catalog,
    c(
      "id",
      "slug",
      "name",
      "folder",
      "description",
      "dashboard_link",
      "bulk_file"
    )
  )
  expect_equal(catalog$id, c(818L, 819L, 1161L, 1166L, 905L))
})

test_that("ontl_catalog() spells out the folder path", {
  with_mock_api(catalog <- ontl_catalog())
  expect_equal(
    catalog$folder[[1]],
    paste(
      "RECURSOS, INFRAESTRUTURAS, EQUIPAMENTOS, TECNOLOGIAS E VE\u00cdCULOS",
      "INFRAESTRUTURAS B\u00c1SICAS",
      "RODOVI\u00c1RIO",
      sep = " > "
    )
  )
})

test_that("ontl_catalog() finds the slug of nodes that have none", {
  with_mock_api(catalog <- ontl_catalog())
  expect_equal(catalog$slug[catalog$id == 1161], "dnit_icm")
  expect_equal(catalog$slug[catalog$id == 1166], "antt_valepedagioobrigatorio")
})

test_that("ontl_catalog() marks datasets without a bulk file as missing", {
  with_mock_api(catalog <- ontl_catalog())
  expect_equal(catalog$bulk_file, c(NA, NA, NA, NA, "128.csv"))
})

test_that("an empty tree gives an empty catalog with the same columns", {
  local_response(
    headers = "Content-Type: application/json",
    body = charToRaw("[]")
  )
  catalog <- ontl_catalog()
  expect_equal(nrow(catalog), 0)
  expect_type(catalog$id, "integer")
  expect_type(catalog$slug, "character")
})

test_that("a tree with an unknown shape gives a classed error", {
  local_response(
    headers = "Content-Type: application/json",
    body = charToRaw('{"nodes":[]}')
  )
  expect_error(ontl_catalog(), class = "rontl_error_response")
})

test_that("a tree with malformed nodes gives a classed error", {
  bodies <- c(
    "[null]",
    "[1]",
    '[{"id":1,"type":"other","name":"x"}]',
    '[{"id":1,"type":"dataset","name":"x","dataset":{"description":"y"}}]',
    '[{"type":"dataset","name":"x","dataset":{"api_link":"y"}}]'
  )
  for (body in bodies) {
    local_response(
      headers = "Content-Type: application/json",
      body = charToRaw(body)
    )
    expect_error(ontl_catalog(), class = "rontl_error_response")
  }
})

test_that("ontl_search() matches names and descriptions", {
  with_mock_api({
    by_name <- ontl_search("ped\u00e1gio")
    by_description <- ontl_search("possibilitando estimar custos")
  })
  expect_true(818L %in% by_name$id)
  expect_equal(by_description$id, 818L)
})

test_that("ontl_search() matches slugs", {
  # ONTL names this dataset "Sinistros em rodovias federais", and only its slug
  # has the more common word.
  with_mock_api(found <- ontl_search("acidente"))
  expect_true("dprf_acidenterodoviafederal" %in% found$slug)
})

test_that("ontl_search() ignores case and accents", {
  with_mock_api({
    accented <- ontl_search("ped\u00e1gio")
    plain <- ontl_search("PEDAGIO")
  })
  expect_equal(plain, accented)
})

test_that("ontl_search() matches accents typed as combining marks", {
  # Text copied from some programs has "a" plus U+0301 instead of U+00E1.
  with_mock_api({
    composed <- ontl_search("ped\u00e1gio")
    combining <- ontl_search("peda\u0301gio")
  })
  expect_equal(combining, composed)
})

test_that("ontl_search() rejects an invalid expression before any request", {
  httr2::local_mocked_responses(function(req) stop("unexpected request"))
  expect_error(ontl_search("["), "pattern.*regular expression")
})

test_that("ontl_search() accepts regular expressions", {
  with_mock_api(found <- ontl_search("^sinistros|^pra\u00e7as"))
  expect_equal(found$id, c(818L, 905L))
})

test_that("ontl_search() returns no rows when nothing matches", {
  with_mock_api(found <- ontl_search("zzz"))
  expect_equal(nrow(found), 0)
  expect_named(found, names(with_mock_api(ontl_catalog())))
})

test_that("ontl_search() rejects anything but one string", {
  for (bad in list(1, NA_character_, "", c("a", "b"), NULL)) {
    expect_error(ontl_search(bad), "pattern")
  }
})
