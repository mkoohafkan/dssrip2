test_that("as.POSIXdss preserves POSIXct values and timezone", {
  x <- as.POSIXct(
    c("2021-01-01 00:00:00", "2021-01-01 12:30:00"),
    tz = "Etc/GMT+0"
  )
  dss <- as.POSIXdss(x)

  expect_s3_class(dss, "POSIXdss")
  expect_s3_class(dss, "POSIXct")
  expect_identical(as.numeric(dss), as.numeric(x))
  expect_identical(attr(dss, "tzone"), attr(x, "tzone"))
})


test_that("as.POSIXdss handles character input", {
  x <- c("2021-01-01 00:00:00", "2021-01-01 12:30:00")
  dss <- as.POSIXdss(x, tz = "UTC")

  expect_s3_class(dss, "POSIXdss")
  expect_identical(as.numeric(dss), as.numeric(as.POSIXct(x, tz = "UTC")))
  expect_identical(
    attr(dss, "tzone"),
    attr(as.POSIXct(x, tz = "UTC"), "tzone")
  )
})


test_that("as.POSIXdss interprets 24:00 as midnight", {
  expect_equal(
    as.POSIXdss("2026-02-01 00:00:00", tz = "UTC"),
    as.POSIXct("2026-02-01 00:00:00", tz = "UTC")
  )
})


test_that("midnights display as 24:00 on the preceding date", {
  x <- as.POSIXct(
    c(
      "2021-01-01 00:00:00",
      "2021-01-02 00:00:00",
      "2021-01-03 00:00:00"
    ),
    tz = "Etc/GMT+0"
  )

  expect_equal(
    format(as.POSIXdss(x)),
    c("31Dec2020 24:00:00", "01Jan2021 24:00:00", "02Jan2021 24:00:00")
  )
})


test_that("non-midnight values retain the POSIXct display", {
  x <- as.POSIXct(
    c("2021-01-01 12:30:00", "2021-01-02 23:59:59"),
    tz = "Etc/GMT+0"
  )

  expect_equal(
    format(as.POSIXdss(x)),
    format.POSIXct(x, format = "%d%b%Y %H:%M:%S")
  )
})


test_that("formatting uses the stored timezone, not the local timezone", {
  withr::local_envvar(c(TZ = "America/Los_Angeles"))
  x <- as.POSIXct(
    c("1946-10-02 00:00:00", "1946-10-03 00:00:00"),
    tz = "Etc/GMT+0"
  )
  dss <- as.POSIXdss(x)
  expect_equal(
    format(dss),
    c("01Oct1946 24:00:00", "02Oct1946 24:00:00")
  )
  # Exercise extra arguments passed through by data-frame formatting.
  expect_equal(
    format(dss, digits = NULL, na.encode = FALSE, justify = "none"),
    c("01Oct1946 24:00:00", "02Oct1946 24:00:00")
  )
})


test_that("format rejects unsupported formats", {
  x <- as.POSIXdss(as.POSIXct("2021-01-01", tz = "UTC"))

  expect_error(format(x, "%Y-%m-%d"))
})


test_that("Date coercion to POSIXdss assumes midnight", {
  x <- as.Date(c("2021-01-01", "2021-01-02"))
  dss <- as.POSIXdss(x, tz = "UTC")

  expect_s3_class(dss, "POSIXdss")
  expect_identical(
    as.numeric(dss),
    as.numeric(as.POSIXct(paste(x, "24:00:00"), tz = "UTC"))
  )
})


test_that("as.POSIXdss handles mixed date and timestamp character input", {
  x <- c("2026-01-02", "2025-01-02 04:30", "2025-03-03 00:00:00")
  dss <- as.POSIXdss(x, tz = "UTC")

  expect_s3_class(dss, "POSIXdss")
  expect_identical(
    as.numeric(dss),
    as.numeric(as.POSIXct(
      c("2026-01-02 24:00:00", "2025-01-02 04:30", "2025-03-03 00:00:00"),
      tz = "UTC"
    ))
  )
})
