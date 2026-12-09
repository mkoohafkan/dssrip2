test_that("NA fill works", {

  v1 = c(1L, 2L, NA, NA, 5L)
  v2 = c(NA, NA, 3L, 4L, NA)

  expect_identical(na_fill(v1), c(1L, 2L, 2L, 2L, 5L))
  expect_identical(na_fill(v1, FALSE), c(1L, 2L, 5L, 5L, 5L))
  expect_identical(na_fill(v2), c(NA, NA, 3L, 4L, 4L))
  expect_identical(na_fill(v2, FALSE), c(3L, 3L, 3L, 4L, NA))
  expect_identical(na_fill(rep(NA, 5)), na_fill(rep(NA, 5), FALSE))
  expect_identical(na_fill(numeric(0)), numeric(0))
})


test_that("DSS timezone works", {

  expect_equal(dss_timezone(""), "Etc/GMT+0")
  expect_equal(dss_timezone(NULL), "Etc/GMT+0")
  expect_equal(dss_timezone(0), "Etc/GMT+0")
  expect_warning(expect_equal(dss_timezone(3600), "Etc/GMT+0"))
  expect_equal(dss_timezone(3600e3), "Etc/GMT-1")
  expect_equal(dss_timezone(-3600e3), "Etc/GMT+1")
  expect_error(dss_timezone(Inf))
  expect_error(dss_timezone(NA))

})


test_that("native DSS times convert using the Julian base and granularity", {
  info <- list(
    julian_base_date = 1L,
    time_granularity_seconds = 3600L,
    time_zone = "Etc/GMT+0"
  )
  times <- dss_times_to_posix(c(0L, 24L), info)

  expect_s3_class(times, "POSIXct")
  expect_identical(
    format(times, "%Y-%m-%d %H:%M:%S", tz = "UTC"),
    c("1900-01-01 00:00:00", "1900-01-02 00:00:00")
  )
  large_time <- dss_times_to_posix(
    40000000L,
    list(
      julian_base_date = 0L,
      time_granularity_seconds = 60L,
      time_zone = "Etc/GMT+0"
    )
  )
  expect_identical(
    large_time,
    as.POSIXct(2400000000, origin = DSS_ORIGIN, tz = "Etc/GMT+0")
  )
  expect_error(dss_times_to_posix(1L, list(julian_base_date = 1L)))
  expect_error(dss_times_to_posix(
    1L,
    list(julian_base_date = 1L, time_granularity_seconds = 0L)
  ))
})

test_that("DSS missing values convert to and from R NA", {
  expect_identical(
    dss_missing_to_na(c(1, DSS_MISSING_VALUE, NA_real_)),
    c(1, NA_real_, NA_real_)
  )
  expect_identical(
    na_to_dss_missing(c(NA_real_, 1)),
    c(DSS_MISSING_VALUE, 1)
  )
  expect_error(dss_missing_to_na("not numeric"))
})
