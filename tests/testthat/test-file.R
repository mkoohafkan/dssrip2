skip_if_no_dss()

test_that("File path normalization works", {
  td <- normalizePath(tempdir(), winslash = "/", mustWork = TRUE)
  cwd <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)

  tf1 <- paste0(td, "\\file.txt")
  tf3 <- "file.txt"
  tf4 <- "./file.txt"
  tf5 <- "/file.txt"

  vf1 <- file.path(td, "file.txt", fsep = "/")
  vf2 <- file.path(cwd, "file.txt", fsep = "/")
  vf3 <- normalizePath(
    file.path(normalizePath("/", mustWork = TRUE), "file.txt"),
    winslash = "/",
    mustWork = FALSE
  )

  expect_error(normalize_path(tf1, TRUE))

  expect_identical(normalize_path(tf1, FALSE), vf1)
  expect_identical(normalize_path(tf3, FALSE), vf2)
  expect_identical(normalize_path(tf4, FALSE), vf2)
  expect_identical(normalize_path(tf5, FALSE), vf3)
})


test_that("DSS 7 file creation and caching work", {
  tf1 <- tempfile(fileext = ".dss")
  tf2 <- tempfile(fileext = ".dss")
  withr::defer(dss_close_all(), priority = "first")
  withr::defer(unlink(c(tf1, tf2)), priority = "last")

  expect_true(dss_create(tf1))
  expect_setequal(.store$list(), normalize_path(tf1, TRUE))

  expect_error(
    dss_create(tf2, version = 6L),
    "DSS version 6 files are not supported by the HEC-DSS C library."
  )
  expect_error(
    dss_create(tf2, version = 7.5),
    "DSS version 7.5 files are not supported by the HEC-DSS C library."
  )
  expect_type(dss_file(tf1), "externalptr")
  expect_identical(
    dss_file(tf1),
    dss_file(normalizePath(tf1, winslash = "/"))
  )
})


test_that("failed opens do not enter the file store", {
  tf1 <- withr::local_file("bad.txt")
  writeLines("not a DSS file", tf1)
  expect_error(dss_file(tf1), "bad.txt is not a DSS file")
  expect_false(normalize_path(tf1, TRUE) %in% .store$list())
})


test_that("DSS 6 open errors explain the unsupported version", {
  local_mocked_bindings(
    dss_file_open_cpp = function(...) {
      stop("Could not open DSS file (HEC-DSS status -700).")
    },
    .package = "dssrip2"
  )

  expect_error(
    dss_open_file("RSMGL_output.dss"),
    "DSS 6 files are not supported"
  )
})


test_that("DSS file close works", {
  tf1 <- tempfile(fileext = ".dss")
  tf2 <- tempfile(fileext = ".dss")
  tf3 <- tempfile(fileext = ".dss")
  tf4 <- tempfile(fileext = ".dss")
  withr::defer(try(dss_close_all(), silent = TRUE), priority = "first")
  withr::defer(unlink(c(tf1, tf2, tf3, tf4)), priority = "last")

  dss_create(tf1)
  dss_create(tf2)
  dss_create(tf3)
  dss_create(tf4)

  expect_setequal(.store$list(), normalize_path(c(tf1, tf2, tf3, tf4), TRUE))
  expect_true(dss_close(tf1))
  expect_setequal(.store$list(), normalize_path(c(tf2, tf3, tf4), TRUE))
  expect_warning(dss_close(tf1), "already closed")

  expect_true(dss_close_all())
  expect_identical(.store$list(), character())
})


test_that("DSS file version detection works for supported files", {
  tf1 <- tempfile(fileext = ".dss")
  withr::defer(dss_close_all(), priority = "first")
  withr::defer(unlink(tf1), priority = "last")
  dss_create(tf1)
  expect_identical(dss_version(tf1), 7L)
  expect_setequal(.store$list(), normalize_path(tf1, TRUE))
})


test_that("DSS squeeze preserves cached file access", {
  tf1 <- tempfile(fileext = ".dss")
  withr::defer(dss_close_all(), priority = "first")
  withr::defer(unlink(tf1), priority = "last")

  expect_true(dss_create(tf1))
  expect_true(dss_squeeze(tf1))
  expect_setequal(.store$list(), normalize_path(tf1, TRUE))
  expect_type(dss_file(tf1), "externalptr")
})
