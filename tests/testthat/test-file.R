skip_if_no_dss_libs <- function() {
  skip_on_cran()
  if (!dss_require()) {
    skip("Could not connect to the HEC-DSS C library")
  }
}

skip_if_no_dss_libs()


test_that("File path normalization works", {

  td = normalizePath(tempdir(), winslash = "/", mustWork = TRUE)
  cwd = normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  
  tf1 = paste0(td, "\\file.txt")
  tf3 = "file.txt"
  tf4 = "./file.txt"
  tf5 = "/file.txt"

  vf1 = file.path(td, "file.txt", fsep = "/")
  vf2 = file.path(cwd, "file.txt", fsep = "/")
  vf3 = normalizePath(file.path(normalizePath("/", mustWork = TRUE),
    "file.txt"), winslash = "/", mustWork = FALSE)

  expect_error(normalize_path(tf1, TRUE))

  expect_identical(normalize_path(tf1, FALSE), vf1)
  expect_identical(normalize_path(tf3, FALSE), vf2)
  expect_identical(normalize_path(tf4, FALSE), vf2)
  expect_identical(normalize_path(tf5, FALSE), vf3)

})


test_that("DSS 7 file creation and caching work", {
  tf1 = tempfile(fileext = ".dss")
  tf2 = tempfile(fileext = ".dss")
  on.exit(unlink(c(tf1, tf2)), add = TRUE)
  on.exit(dss_close_all(), add = TRUE)

  expect_true(dss_create(tf1))
  expect_setequal(.store$list(), normalize_path(tf1, TRUE))

  expect_error(dss_create(tf2, version = 6L), "Only DSS version 7")
  expect_error(dss_create(tf2, version = 7.5), "Only DSS version 7")
  expect_type(dss_file(tf1), "externalptr")
  expect_identical(dss_file(tf1), dss_file(normalizePath(tf1,
    winslash = "/")))
})

test_that("failed opens do not enter the file store", {
  path = tempfile(fileext = ".dss")
  writeLines("not a DSS file", path)
  on.exit(unlink(path), add = TRUE)

  expect_error(dss_file(path), "Could not open DSS file")
  expect_false(normalize_path(path, TRUE) %in% .store$list())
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
  tf1 = tempfile(fileext = ".dss")
  tf2 = tempfile(fileext = ".dss")
  tf3 = tempfile(fileext = ".dss")
  tf4 = tempfile(fileext = ".dss")
  on.exit(unlink(c(tf1, tf2, tf3, tf4)), add = TRUE)

  dss_create(tf1)
  dss_create(tf2)
  dss_create(tf3)
  dss_create(tf4)

  expect_setequal(.store$list(), normalize_path(c(tf1, tf2, tf3, tf4),
    TRUE))
  expect_true(dss_close(tf1))
  expect_setequal(.store$list(), normalize_path(c(tf2, tf3, tf4),
    TRUE))
  expect_warning(dss_close(tf1), "already closed")

  expect_true(dss_close_all())
  expect_identical(.store$list(), character())

})



test_that("DSS file version detection works for supported files", {
  tf1 = tempfile(fileext = ".dss")
  on.exit(unlink(tf1), add = TRUE)
  on.exit(dss_close_all(), add = TRUE)

  dss_create(tf1)
  expect_identical(dss_version(tf1), 7L)
  expect_setequal(.store$list(), normalize_path(tf1, TRUE))
})

test_that("DSS squeeze preserves cached file access", {
  tf1 = tempfile(fileext = ".dss")
  on.exit(unlink(tf1), add = TRUE)
  on.exit(dss_close_all(), add = TRUE)

  expect_true(dss_create(tf1))
  expect_true(dss_squeeze(tf1))
  expect_setequal(.store$list(), normalize_path(tf1, TRUE))
  expect_type(dss_file(tf1), "externalptr")
})

test_that("DSS version conversion is explicitly unsupported", {
  expect_error(dss_convert("unused.dss", 6L),
    "conversion is not supported")
})
