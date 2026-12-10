#' dssrip2
#'
#' An R interface to the native HEC-DSS C API, allowing access to DSS files
#' from R and many common hydrologic models.
#' This is a rewrite of the original "dssrip" package.
#' @useDynLib dssrip2, .registration = TRUE
#'
"_PACKAGE"

.onAttach <- function(libname, pkgname) {
  if (!isTRUE(getOption("dss.autoconnect", FALSE))) {
    packageStartupMessage("Run dss_connect() to initialize.")
    return(invisible())
  }

  tryCatch(
    {
      dss_connect()
      packageStartupMessage("HEC-DSS native library loaded.")
    },
    error = function(e) {
      packageStartupMessage(
        "Automatic DSS connection could not be completed: ",
        conditionMessage(e),
        ". Call dss_connect() manually to retry."
      )
    }
  )
}

.onDetach <- function() {
  dss_close_all()
}
