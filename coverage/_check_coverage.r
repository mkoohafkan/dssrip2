local({
  old_val = Sys.getenv("NOT_CRAN")
  cwd = getwd()
  on.exit({
    Sys.setenv(NOT_CRAN = old_val)
    setwd(cwd)
  })
  Sys.setenv(NOT_CRAN = "true")
  coverage = covr::package_coverage(type = "tests")
  setwd("coverage")
  covr::report(coverage, file = "coverage.html")
})
