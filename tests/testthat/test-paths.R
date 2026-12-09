test_that("native DSS catalog retrieval works", {
  skip_on_cran()
  if (!dss_require()) {
    skip("Could not connect to the HEC-DSS C library")
  }

  on.exit(dss_close_all(), add = TRUE)

  exfile = system.file("extdata/example.dss", package = "dssrip2")
  all_paths = dss_catalog(exfile, pattern = "*", condensed = FALSE)
  all_paths_c = dss_catalog(exfile, pattern = "*", condensed = TRUE)
  paths1 = dss_catalog(exfile, pattern = "^/BRANDYWINE CREEK/.*/$",
    condensed = FALSE)
  paths1_c = dss_catalog(exfile, pattern = "^/BRANDYWINE CREEK/.*/$",
    condensed = TRUE)
  paths2 = dss_catalog(exfile, pattern = "^/.*/.*/.*/.*/IR-CENTURY/.*$",
    condensed = FALSE)
  paths2_c = dss_catalog(exfile, pattern = "^/.*/.*/.*/.*/IR-CENTURY/.*$",
    condensed = TRUE)

  expect_identical(length(all_paths), 75L)
  expect_identical(length(all_paths_c), 6L)

  expect_identical(length(paths1), 75L)
  expect_identical(length(paths1_c), 6L)
  expect_identical(all(paths1 %in% all_paths), TRUE)
  expect_identical(all(paths1 %in% all_paths_c), FALSE)
  expect_identical(all(paths1_c %in% all_paths_c), TRUE)

  expect_identical(length(paths2), 4L)
  expect_identical(length(paths2_c), 2L)
  expect_identical(all(paths2 %in% all_paths), TRUE)
  expect_identical(all(paths2 %in% all_paths_c), FALSE)
  expect_identical(all(paths2_c %in% all_paths_c), TRUE)

})


test_that("path parts works", {

  path = "/BRANDYWINE CREEK/WILMINGTON, DE/FLOW/01JAN2012/1DAY/USGS/"
  parts = dss_parts_split(path)
  parts_all = dss_parts_split(path, keep = TRUE)

  expect_identical(names(parts), LETTERS[1:6])
  expect_identical(names(parts_all), c("path", LETTERS[1:6]))
  expect_identical(parts, parts_all[LETTERS[1:6]])
  expect_identical(parts_all[["path"]], path)
  expect_identical(parts[["A"]], "BRANDYWINE CREEK")
  expect_identical(parts[["B"]], "WILMINGTON, DE")
  expect_identical(parts[["C"]], "FLOW")
  expect_identical(parts[["D"]], "01JAN2012")
  expect_identical(parts[["E"]], "1DAY")
  expect_identical(parts[["F"]], "USGS")
  expect_error(dss_parts_split("/hg/d"))
  expect_error(dss_parts_split(NA_character_))

  condensed = dss_condense_catalog(c(
    "/A/B/C/01JAN2012/1DAY/X/",
    "/A/B/C/02JAN2012/1DAY/X/",
    "/A/B/C//1MONTH/X/"
  ))
  expect_identical(condensed,
    c("/A/B/C/*/1DAY/X/", "/A/B/C//1MONTH/X/"))

  new_path = dss_parts_replace(path, list(B = "DE", D = ""))
  expect_identical(new_path, "/BRANDYWINE CREEK/DE/FLOW//1DAY/USGS/")
  expect_error(dss_parts_replace(path, list(A = NULL)))
  expect_error(dss_parts_replace(path, list(G = "foo")))
  expect_error(dss_parts_combine("/hg/d"))

  expect_identical(path,  dss_parts_combine(parts))

})
