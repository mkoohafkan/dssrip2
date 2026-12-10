test_that("HEC-DSS C API version is reported", {
  skip_if_no_dss()

  expect_type(dss_api_version(), "character")
})
