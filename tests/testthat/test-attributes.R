test_that("DSS metadata can be added to time-series and paired data", {
  ts <- data.frame(
    datetime = as.POSIXct("2021-01-01", tz = "Etc/GMT+0"),
    flow = 10
  )
  expect_error(dss_add_attributes(ts), "Missing required attributes")

  ts_attributes <- list(type = "PER-AVER", units = "cfs")
  ts_with_attributes <- dss_add_attributes(ts, ts_attributes)
  expect_identical(dss_attributes(ts_with_attributes), ts_attributes)
  expect_error(
    dss_add_attributes(ts_with_attributes, list(foo = "bar")),
    "Unrecognized attributes"
  )

  paired <- data.frame(flow = 10, stage = 1.5)
  paired_attributes <- list(
    xtype = "UNT",
    ytype = "UNT",
    xunits = "cfs",
    yunits = "feet"
  )
  expect_error(dss_add_attributes(paired), "Missing required attributes")
  paired_with_attributes <- dss_add_attributes(paired, paired_attributes)
  expect_identical(dss_attributes(paired_with_attributes), paired_attributes)
})

test_that("time-series reads retain native DSS attributes", {
  skip_if_no_dss()
  withr::defer(dss_close_all())

  exfile <- system.file("extdata/example.dss", package = "dssrip2")
  path <- "/BRANDYWINE CREEK/WILMINGTON, DE/FLOW/01JAN2012/1DAY/USGS/"

  result <- dss_read(exfile, path)

  expect_identical(
    attr(result, "dss_attributes"),
    list(type = "PER-AVER", units = "cfs")
  )
})

test_that("paired-data reads retain native DSS attributes", {
  skip_if_no_dss()
  withr::defer(dss_close_all())

  exfile <- system.file("extdata/example.dss", package = "dssrip2")
  path <- paste0(
    "/BRANDYWINE CREEK/WILMINGTON, DE/FLOW-STAGE///",
    "GENERATED DATA PAIRS/"
  )

  result <- dss_read(exfile, path)

  expect_identical(
    attr(result, "dss_attributes"),
    list(
      xparameter = "FLOW",
      yparameter = "STAGE",
      xtype = "UNT",
      ytype = "UNT",
      xunits = "cfs",
      yunits = "feet"
    )
  )
})
