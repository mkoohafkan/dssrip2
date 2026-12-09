#' dssrip2
#'
#' An R interface to the native HEC-DSS C API, allowing access to DSS files
#' from R and many common hydrologic models.
#' This is a rewrite of the original "dssrip" package.
#' @useDynLib dssrip2, .registration = TRUE
#'
"_PACKAGE"

.onAttach = function(libname, pkgname) {
  packageStartupMessage("Run dss_connect() to initialize.")
}

.onDetach = function() {
  dss_close_all()
}
