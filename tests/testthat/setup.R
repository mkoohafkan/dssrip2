skip_if_no_dss = function() {
  skip_on_cran()

  dss_home_ci <- Sys.getenv("DSS_HOME_CI")
  if (nzchar(dss_home_ci) && isTRUE(dss_require(dss_home_ci))) {
    return(invisible(TRUE))
  }
  if (isTRUE(dss_require())) {
    return(invisible(TRUE))
  }
  skip("Could not connect to DSS")
}
