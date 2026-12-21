skip_if_no_dss()

test_that("timeseries read works", {
  on.exit(dss_close_all(), add = TRUE)
  exfile <- system.file("extdata/example.dss", package = "dssrip2")
  path <- "/BRANDYWINE CREEK/WILMINGTON, DE/FLOW/*/1DAY/USGS/"

  # default behavior
  ts1 <- dss_read(exfile, path)
  expect_s3_class(ts1, "data.frame")
  expect_identical(nrow(ts1), 24107L)
  expect_identical(names(ts1), c("datetime", "flow"))

  # test single date
  path1d <- "/BRANDYWINE CREEK/WILMINGTON, DE/FLOW/03DEC1999/1DAY/USGS/"
  ts1d <- dss_read(exfile, path1d)
  expect_identical(nrow(ts1d), 1L)
  expect_identical(ts1d$datetime, as.POSIXdss("1999-12-03", tz = "Etc/GMT+0"))

  # test date range
  path1r <- "/BRANDYWINE CREEK/WILMINGTON, DE/FLOW/01DEC1999 - 05DEC1999/1DAY/USGS/"
  ts1r <- dss_read(exfile, path1r)
  expect_identical(nrow(ts1r), 5L)
  expect_identical(
    min(ts1r$datetime),
    as.POSIXdss("1999-12-01", tz = "Etc/GMT+0")
  )
  expect_identical(
    max(ts1r$datetime),
    as.POSIXdss("1999-12-05", tz = "Etc/GMT+0")
  )

  # test missing values and timestamps
  path2 <- "/BRANDYWINE CREEK/WILMINGTON, DE/GAGE HEIGHT/*/15MIN/USGS/"
  ts2 <- dss_read(exfile, path2)
  expect_s3_class(ts2[[1]], "POSIXdss")
  expect_type(ts2[[2]], "double")
  expect_identical(nrow(ts2), 2881L)
  expect_identical(sum(is.na(ts2[[2]])), 9L)

  # irregular time series
  path3 <- "/BRANDYWINE CREEK/WILMINGTON, DE/FLOW-ANNUAL PEAK//IR-CENTURY/USGS/"
  ts3 <- dss_read(exfile, path3)
  expect_identical(nrow(ts3), 67L)
  expect_s3_class(ts3[[1]], "POSIXdss")
  expect_identical(names(ts3), c("datetime", "flow-annual peak"))
})


test_that("date range timeseries read works", {
  on.exit(dss_close_all(), add = TRUE)
  exfile <- system.file("extdata/example.dss", package = "dssrip2")
  path <- "/BRANDYWINE CREEK/WILMINGTON, DE/FLOW/01OCT2001 - 30SEP2002/1DAY/USGS/"
  # default behavior
  ts1 <- dss_read(exfile, path)
  expect_s3_class(ts1, "data.frame")
  expect_identical(nrow(ts1), 365L)
  expect_identical(names(ts1), c("datetime", "flow"))
  expect_identical(names(ts1), c("datetime", "flow"))
  expect_identical(
    min(ts1$datetime),
    as.POSIXdss("2001-10-01 24:00:00", tz = "Etc/GMT+0")
  )
  expect_identical(
    max(ts1$datetime),
    as.POSIXdss("2002-09-30 24:00:00", tz = "Etc/GMT+0")
  )
})


test_that("paired data read works", {
  on.exit(dss_close_all(), add = TRUE)
  exfile <- system.file("extdata/example.dss", package = "dssrip2")
  path <- "/BRANDYWINE CREEK/WILMINGTON, DE/FLOW-STAGE///GENERATED DATA PAIRS/"
  pd <- dss_read(exfile, path)
  expect_s3_class(pd, "data.frame")
  expect_type(pd[[1]], "double")
  expect_type(pd[[2]], "double")
  expect_identical(nrow(pd), 67L)
  expect_identical(names(pd), c("flow", "stage"))
})


test_that("grid data read works", {
  skip("need to create grid example")
  on.exit(dss_close_all(), add = TRUE)
  exfile <- system.file("extdata/example.dss", package = "dssrip2")
  #  path = "/SHG/LCOLORADO/PRECIP/02JAN2020:1500/02JAN2020:1600/Ex15/"

  # gd = dss_read(f, path)
  # expect_s4_class(gd, "SpatRaster")
})
