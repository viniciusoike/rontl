# These tests warn when the undocumented API changes shape.

test_that("live: the catalog still lists datasets", {
  skip_if_not_live()
  catalog <- ontl_catalog()
  expect_gt(nrow(catalog), 200)
  expect_false(anyNA(catalog$slug))
  crashes <- catalog[catalog$slug == "dprf_acidenterodoviafederal", ]
  expect_equal(crashes$bulk_file, "128.csv")
})
