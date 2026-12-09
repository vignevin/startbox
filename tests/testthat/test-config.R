test_that("sheet_name returns the mapped sheet name", {
  expect_equal(sheet_name("plot"), "placette")
  expect_equal(sheet_name("moda"), "modalite")
  expect_equal(sheet_name("data"), "data")
  expect_equal(sheet_name("log"), "log")
})

test_that("sheet_name errors on unknown key", {
  expect_error(sheet_name("foo"), "Unknown sheet key")
  expect_error(sheet_name(c("plot", "moda")), "Unknown sheet key")
  expect_error(sheet_name(NULL), "Unknown sheet key")
})
