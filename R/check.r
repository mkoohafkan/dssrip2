#' Assert the Native Library Is Connected
#'
#' Stop with an error unless the HEC-DSS library registered by
#' `dss_connect()` is still loaded.
#'
#' @return No value; called to validate the active native connection.
#' @keywords internal
assert_dss_connected <- function() {
  library_path <- hecCLibraryConnectionDB$DSS_LIBRARY_PATH
  if (is.null(library_path) || !dss_library_is_loaded(library_path)) {
    stop(
      "DSS connection not active. Did you connect to DSS using ",
      "dss_connect()",
      "?"
    )
  }
}
