skip_if_no_dss()

test_that("regular time series writing works", {
  withr::defer(dss_close_all(), priority = "first")
  withr::defer(unlink(tf), priority = "last")
  tf <- tempfile(fileext = ".dss")
  dss_create(tf)

  d <- data.frame(
    datetime = seq(
      as.POSIXdss("2021-01-01", tz = "Etc/GMT+0"),
      as.POSIXdss("2021-01-05", tz = "Etc/GMT+0"),
      by = "1 day"
    ),
    flow = c(10, 12, NA, 13, 10) * 1000
  )
  d <- dss_add_attributes(d, list(type = "PER-AVER", units = "cfs"))
  path <- "/Fake Creek/Fake Town/FLOW//1DAY/FAKE/"

  expect_error(dss_write(d, tempfile(fileext = ".dss"), path))
  expect_true(dss_write(d, tf, path))
  expect_identical(dss_read(tf, path), d)
})


test_that("irregular time series writing works", {
  withr::defer(dss_close_all(), priority = "first")
  withr::defer(unlink(tf), priority = "last")
  tf <- tempfile(fileext = ".dss")
  dss_create(tf)

  d <- data.frame(
    datetime = as.POSIXdss(
      c("2021-01-01 00:00:00", "2021-01-02 01:00:00", "2021-01-04 00:00:00"),
      tz = "Etc/GMT+0"
    ),
    flow = c(10, 12, 13) * 1000
  )
  d <- dss_add_attributes(d, list(type = "INST-VAL", units = "cfs"))
  path <- "/Fake Creek/Fake Town/FLOW//IR-DAY/IRREGULAR/"

  expect_true(dss_write(d, tf, path))
  expect_identical(dss_read(tf, path), d)
})


test_that("tibble time series writing works", {
  skip_if_not_installed("tibble")

  withr::defer(dss_close_all(), priority = "first")
  withr::defer(unlink(tf), priority = "last")
  tf <- tempfile(fileext = ".dss")
  dss_create(tf)

  d <- data.frame(
    datetime = seq(
      as.POSIXdss("2021-01-01", tz = "Etc/GMT+0"),
      as.POSIXdss("2021-01-05", tz = "Etc/GMT+0"),
      by = "1 day"
    ),
    flow = c(10, 12, NA, 13, 10) * 1000
  )
  d <- dss_add_attributes(d, list(type = "PER-AVER", units = "cfs"))
  path <- "/Fake Creek/Fake Town/FLOW//1DAY/FAKE/"

  expect_true(dss_write(tibble::as_tibble(d), tf, path))
  expect_identical(dss_read(tf, path), d)
})


test_that("writing time series without DSS attributes fails", {
  withr::defer(dss_close_all(), priority = "first")
  withr::defer(unlink(tf), priority = "last")
  tf <- tempfile(fileext = ".dss")
  dss_create(tf)

  d <- data.frame(
    datetime = seq(
      as.POSIXdss("2021-01-01", tz = "Etc/GMT+0"),
      as.POSIXdss("2021-01-05", tz = "Etc/GMT+0"),
      by = "1 day"
    ),
    flow = c(10, 12, NA, 13, 10) * 1000
  )
  path <- "/Fake Creek/Fake Town/FLOW//1DAY/FAKE/"

  expect_error(dss_write(d, tf, path))
})


test_that("writing time series with invalid timestamps fails", {
  withr::defer(dss_close_all(), priority = "first")
  withr::defer(unlink(tf), priority = "last")
  tf <- tempfile(fileext = ".dss")
  dss_create(tf)

  d <- data.frame(
    datetime = as.POSIXct(
      c(1230811200, 1230813000, 1230771600, 1230773400, 1230775200, 1230777000),
      tz = "GMT"
    ),
    elev = c(106.9, 106.95, 107.05, 107.1, 107.15, 107.25)
  )
  d <- dss_add_attributes(d, list(type = "INST-VAL", units = "ft"))
  path <- "/DCR Ops Data/Boston, MA/ELEV//30MIN/Basin Elev (ft MDC)/"

  expect_error(dss_write(d, tf, path))

  # Duplicate timestamps
  d$datetime <- as.POSIXct(
    c(1230811200, 1230813000, 1230814800, 1230814800, 1230816600, 1230818400),
    tz = "GMT"
  )
  expect_error(dss_write(d, tf, path))
})


test_that("writing regular time series with mismatched intervals fails", {
  withr::defer(dss_close_all(), priority = "first")
  withr::defer(unlink(tf), priority = "last")
  tf <- tempfile(fileext = ".dss")
  dss_create(tf)

  d <- data.frame(
    datetime = as.POSIXdss(
      c("2021-01-01", "2021-01-03"),
      tz = "Etc/GMT+0"
    ),
    flow = c(10, NA) * 1000
  )
  d <- dss_add_attributes(d, list(type = "PER-AVER", units = "cfs"))
  path <- "/Fake Creek/Fake Town/FLOW//1DAY/FAKE/"

  expect_error(
    dss_write(d, tf, path),
    "do not match the DSS interval"
  )
})


test_that("paired data writing works", {
  withr::defer(dss_close_all(), priority = "first")
  withr::defer(unlink(tf), priority = "last")
  tf <- tempfile(fileext = ".dss")
  dss_create(tf)

  d <- data.frame(
    flow = c(10, 12, 14, 13, 10) * 1000,
    stage = c(17.1, 17.3, 17.6, 17.4, 17.2)
  )
  d <- dss_add_attributes(
    d,
    list(xtype = "UNT", ytype = "UNT", xunits = "cfs", yunits = "stage")
  )
  path <- "/Fake Creek/Fake Town/FLOW-STAGE///FAKE/"

  expect_true(dss_write(d, tf, path))
  expect_equal(
    dss_read(tf, path),
    d,
    tolerance = 1e-5,
    ignore_attr = "dss_attributes"
  )
  expect_equal(
    attr(dss_read(tf, path), "dss_attributes")[-c(1, 2)],
    attr(d, "dss_attributes")
  )
})


test_that("paired data writing supports multiple curves and missing values", {
  withr::defer(dss_close_all(), priority = "first")
  withr::defer(unlink(tf), priority = "last")
  tf <- tempfile(fileext = ".dss")
  dss_create(tf)

  d <- data.frame(
    flow = c(10, 12, NA, 13, 15) * 1000,
    foo = c(17.1, 17.2, 17.3, 17.4, 17.6),
    bar = c(13.7, 13.8, 13.8, 13.9, 14.1),
    baz = c(10.36, 10.3, 10.4, 10.4, 10.0)
  )
  d <- dss_add_attributes(
    d,
    list(xunits = "cfs", yunits = "feet", xtype = "UNT", ytype = "UNT")
  )
  path <- "/Fake Creek/Fake Town/FLOW-STAGE///FAKE2/"

  expect_true(dss_write(d, tf, path))
  expect_equal(
    dss_read(tf, path),
    d,
    tolerance = 1e-5,
    ignore_attr = "dss_attributes"
  )
})


test_that("writing paired data without DSS attributes fails", {
  withr::defer(dss_close_all(), priority = "first")
  withr::defer(unlink(tf), priority = "last")
  tf <- tempfile(fileext = ".dss")
  dss_create(tf)

  d <- data.frame(
    flow = c(10, 12, 14, 13, 10) * 1000,
    stage = c(17.1, 17.3, 17.6, 17.4, 17.2)
  )
  path <- "/Fake Creek/Fake Town/FLOW-STAGE///FAKE/"

  expect_error(dss_write(d, tf, path))
})


test_that("tibble paired data writing works", {
  skip_if_not_installed("tibble")

  withr::defer(dss_close_all(), priority = "first")
  withr::defer(unlink(tf), priority = "last")
  tf <- tempfile(fileext = ".dss")
  dss_create(tf)

  d <- data.frame(
    flow = c(10, 12, 14, 13, 10) * 1000,
    stage = c(17.1, 17.3, 17.6, 17.4, 17.2)
  )
  d <- dss_add_attributes(
    d,
    list(xtype = "UNT", ytype = "UNT", xunits = "cfs", yunits = "stage")
  )
  path <- "/Fake Creek/Fake Town/FLOW-STAGE///FAKE3/"

  expect_true(dss_write(tibble::as_tibble(d), tf, path))
  expect_equal(
    dss_read(tf, path),
    d,
    tolerance = 1e-5,
    ignore_attr = "dss_attributes"
  )
  expect_equal(
    attr(dss_read(tf, path), "dss_attributes")[-c(1, 2)],
    attr(d, "dss_attributes")
  )
})


test_that("paired data writing supports duplicate x-ordinates", {
  withr::defer(dss_close_all(), priority = "first")
  withr::defer(unlink(tf), priority = "last")
  tf <- tempfile(fileext = ".dss")
  dss_create(tf)

  d <- data.frame(
    flow = c(10, 12, 12, 13, 10) * 1000,
    stage = c(17.1, 17.3, 17.6, 17.4, 17.2)
  )
  d <- dss_add_attributes(
    d,
    list(xunits = "cfs", yunits = "feet", xtype = "UNT", ytype = "UNT")
  )
  path <- "/Fake Creek/Fake Town/FLOW-STAGE///FAKE4/"

  expect_true(dss_write(d, tf, path))
  expect_equal(
    dss_read(tf, path),
    d,
    tolerance = 1e-5,
    ignore_attr = "dss_attributes"
  )
})


test_that("grid data writing is not implemented", {
  skip("Grid writing is not implemented.")
})


test_that("deleting records works", {
  withr::defer(dss_close_all(), priority = "first")
  withr::defer(unlink(tf), priority = "last")

  d <- data.frame(
    datetime = seq(
      as.POSIXct("2021-01-01", tz = "Etc/GMT+0"),
      as.POSIXct("2021-01-05", tz = "Etc/GMT+0"),
      by = "1 day"
    ),
    flow = c(10, 12, NA, 13, 10) * 1000
  )
  d <- dss_add_attributes(d, list(type = "PER-AVER", units = "cfs"))

  tf <- tempfile(fileext = ".dss")
  dss_create(tf)

  path1 <- "/Fake Creek/Fake Town/FLOW//1DAY/FAKE/"
  path2 <- "/Another Fake Creek/Fake Town/FLOW//1DAY/FAKE/"

  dss_write(d, tf, path1)
  dss_write(d, tf, path2)

  # error when supplied path does not exist
  expect_error(dss_delete(
    tf,
    "/Fake Creek/Fake Town/FLOW//1DAY/NOT EXIST/",
    full = TRUE
  ))

  delete_path2 <- "/ANOTHER FAKE CREEK/FAKE TOWN/FLOW/01JAN2020/1DAY/FAKE/"
  expect_true(dss_delete(tf, path1, full = TRUE))
  expect_true(dss_delete(tf, delete_path2, full = FALSE))

  expect_identical(dss_catalog(tf, path1, condensed = TRUE), character(0))
  expect_identical(
    dss_catalog(tf, delete_path2, condensed = FALSE),
    character(0)
  )
  expect_identical(
    dss_catalog(
      tf,
      dss_parts_replace(path2, list(D = "*")),
      condensed = FALSE
    ),
    "/Another Fake Creek/Fake Town/FLOW/01Jan2021/1Day/FAKE/"
  )
})
