test_that("message levels require whole numbers from zero through 15", {
  expect_error(dss_message_level(-1L), "between 0 and 15")
  expect_error(dss_message_level(16L), "between 0 and 15")
  expect_error(dss_message_level(1.5), "between 0 and 15")
  expect_error(dss_message_level(1 + 0i), "between 0 and 15")
  expect_error(dss_message_level(NA_integer_), "between 0 and 15")
})

test_that("message level is set through the native DSS library", {
  skip_if_no_dss()
  original_level <- getOption("dss.messagelevel", 2L)
  on.exit(dss_message_level(original_level), add = TRUE)

  expect_invisible(dss_message_level(1L))
})

test_that("dss_connect applies the configured message level", {
  skip_if_no_dss()
  old_level <- getOption("dss.messagelevel")
  on.exit(options(dss.messagelevel = old_level), add = TRUE)
  options(dss.messagelevel = NULL)
  seen_level <- NULL

  local_mocked_bindings(
    dss_message_level = function(message_level) {
      seen_level <<- message_level
      invisible(TRUE)
    },
    .package = "dssrip2"
  )

  dss_connect()
  expect_identical(seen_level, 2L)

  options(dss.messagelevel = 1L)
  dss_connect()
  expect_identical(seen_level, 1L)
})
