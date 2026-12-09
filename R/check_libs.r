#' @describeIn dss-assertions
#'
#' Assert that the HEC-DSS C library has been loaded.
#'
#' @keywords internal
assert_dss_libs_connected = function() {
  library_path = hecCLibraryConnectionDB$DSS_LIBRARY_PATH
  if (is.null(library_path) || !dss_library_is_loaded(library_path)) {
    stop("DSS connection not active. Did you connect to DSS using ",
      "dss_connect()", "?")
  }
}