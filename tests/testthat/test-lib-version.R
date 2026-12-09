test_that("HEC-DSS C API version is reported", {
  if (!dss_require()) {
    skip("Could not connect to the HEC-DSS C library")
  }

  expect_identical(dss_lib_api_version(), "0.5.0")
})
