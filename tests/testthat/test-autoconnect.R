test_that("automatic connection is opt-in", {
  old_options <- options(dss.autoconnect = NULL)
  on.exit(options(old_options), add = TRUE)

  on_attach <- getFromNamespace(".onAttach", "dssrip2")
  expect_message(on_attach("", "dssrip2"), "Run dss_connect\\(\\)")
})

test_that("automatic connection loads the library when enabled", {
  old_options <- options(dss.autoconnect = TRUE)
  on.exit(options(old_options), add = TRUE)
  connected <- FALSE
  local_mocked_bindings(
    dss_connect = function() {
      connected <<- TRUE
    },
    .package = "dssrip2"
  )

  on_attach <- getFromNamespace(".onAttach", "dssrip2")
  expect_message(on_attach("", "dssrip2"), "native library loaded")
  expect_true(connected)
})

test_that("automatic connection failures are reported without blocking attach", {
  old_options <- options(dss.autoconnect = TRUE)
  on.exit(options(old_options), add = TRUE)
  local_mocked_bindings(
    dss_connect = function() {
      stop("library unavailable")
    },
    .package = "dssrip2"
  )

  on_attach <- getFromNamespace(".onAttach", "dssrip2")
  expect_message(
    on_attach("", "dssrip2"),
    "Automatic DSS connection could not be completed: library unavailable"
  )
})
