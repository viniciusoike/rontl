# These tests warn when the undocumented API changes shape.

test_that("live: the catalog still lists datasets", {
  skip_if_not_live()
  catalog <- ontl_catalog()
  expect_gt(nrow(catalog), 200)
  expect_false(anyNA(catalog$slug))
  crashes <- catalog[catalog$slug == "dprf_acidenterodoviafederal", ]
  expect_equal(crashes$bulk_file, "128.csv")
})

test_that("live: the metadata still declares SQL types", {
  skip_if_not_live()
  meta <- ontl_meta("dprf_acidenterodoviafederal")
  expect_true(all(c("int_ano", "vhr_uf", "vhr_rodovia") %in% meta$column))
  expect_equal(meta$type[meta$column == "int_ano"], "integer")
  # A type outside this list would come back unparsed.
  expect_true(all(meta$type %in% names(type_parsers)))
})
