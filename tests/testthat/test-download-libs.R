test_that("default native library directory follows platform conventions", {
  expected <- if (.Platform$OS.type == "windows") {
    user_dir <- Sys.getenv("LOCALAPPDATA")
    if (!nzchar(user_dir)) {
      user_dir <- path.expand("~")
    }
    normalizePath(
      file.path(user_dir, "dssrip2", "hecdss"),
      mustWork = FALSE
    )
  } else {
    file.path(path.expand("~"), ".dssrip2", "hecdss")
  }

  expect_identical(dss_lib_default_dir(), expected)
})

test_that("dss_install_libs rejects unsupported library versions", {
  skip_if_not_installed("curl")
  skip_if_not_installed("jsonlite")
  skip_if_not_installed("digest")

  expect_error(
    dss_install_libs(
      install_path = tempfile("dssrip2-unsupported-heclib-"),
      version = "7-IQ-12"
    ),
    "not supported by this dssrip2 version"
  )
})

test_that("dss_install_libs downloads the native library", {
  skip_if_offline(host = "www.hec.usace.army.mil")
  skip_on_os("mac")
  skip_if_not_installed("curl")
  skip_if_not_installed("jsonlite")
  skip_if_not_installed("digest")

  install_dir <- tempfile("dssrip2-hecdss-")
  on.exit(unlink(install_dir, recursive = TRUE), add = TRUE)

  installed <- normalizePath(dss_install_libs(install_dir), winslash = "/")

  expect_identical(
    installed,
    normalizePath(install_dir, winslash = "/", mustWork = TRUE)
  )
  expect_true(file.exists(file.path(install_dir, dss_lib_platform()$library)))
  expect_error(
    dss_install_libs(install_dir, overwrite = FALSE),
    "already exists"
  )
})
