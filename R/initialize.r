hecCLibraryConnectionDB = new.env()


#' @rdname dss_connect
#' @export
dss_check_connection = function() {
  library_path = hecCLibraryConnectionDB$DSS_LIBRARY_PATH
  if (is.null(library_path) || !dss_library_is_loaded(library_path)) {
    stop("HEC-DSS C library is not loaded. ",
      "Call dss_connect() first.", call. = FALSE)
  }
  invisible()
}


#' @rdname dss_connect
#' @export
dss_require = function(dss_home = getOption("dss.lib")) {
  result = try(dss_connect(dss_home), silent = TRUE)
  if (inherits(result, "try-error")) {
    invisible(FALSE)
  } else {
    invisible(TRUE)
  }
}


#' Connect To DSS
#'
#' Load the HEC-DSS C library into the current R session.
#'
#' @param dss_home The directory containing the HEC-DSS C library. Defaults
#'   to `getOption("dss.lib")`, then the directory used by
#'   [dss_install_libs()].
#' @return `dss_connect()` and `dss_check_connection()` return
#'   invisibly. `dss_require()` returns `TRUE` if the library is loaded
#'   successfully and `FALSE` otherwise.
#'
#' @details Loading the library does not open a DSS file. The C library stays
#'   loaded for the lifetime of the R session.
#'
#' @seealso [dss_install_libs()]
#' @rdname dss_connect
#' @export
dss_connect = function(dss_home = getOption("dss.lib")) {
  platform = dss_lib_platform()
  if (is.null(dss_home)) {
    dss_home = dss_lib_default_dir()
  }
  if (length(dss_home) != 1L || is.na(dss_home) ||
      !nzchar(dss_home)) {
    stop("'dss_home' must be a single directory path.", call. = FALSE)
  }
  if (!dir.exists(dss_home)) {
    stop("HEC-DSS library directory does not exist: ", dss_home,
      call. = FALSE)
  }

  library_path = normalizePath(
    file.path(dss_home, platform$library),
    winslash = "/", mustWork = TRUE
  )

  current_path = hecCLibraryConnectionDB$DSS_LIBRARY_PATH
  if (!is.null(current_path) && dss_library_is_loaded(current_path)) {
    if (!identical(tolower(current_path), tolower(library_path))) {
      stop("A different HEC-DSS C library is already loaded from ",
        current_path, ". Restart R to switch libraries.", call. = FALSE)
    }
    return(invisible())
  }

  dll_info = dss_find_loaded_library(library_path)
  if (is.null(dll_info)) {
    dll_info = tryCatch(
      dyn.load(library_path, local = TRUE, now = TRUE,
        DLLpath = dirname(library_path)),
      error = function(e) {
        stop("Could not load HEC-DSS C library at ", library_path,
          ": ", conditionMessage(e), call. = FALSE)
      }
    )
  }

  assign("DSS_LIBRARY_PATH", library_path, hecCLibraryConnectionDB)
  assign("DSS_LIBRARY", dll_info, hecCLibraryConnectionDB)
  invisible()
}


#' Get HEC-DSS C API Version
#'
#' Return the C API version of the loaded HEC-DSS library.
#'
#' @return A character scalar containing the API version, such as `"0.5.0"`.
#' @details This is the C API version, not the HEC-DSS library release label
#'   such as `7-JA-9`.
#' @export
dss_lib_api_version = function() {
  dss_file_api_version_cpp(dss_lib_symbol("hec_dss_api_version"))
}


dss_find_loaded_library = function(library_path) {
  dlls = getLoadedDLLs()
  dll_paths = vapply(dlls, function(dll) {
    path = dll[["path"]]
    if (is.null(path) || !nzchar(path)) {
      ""
    } else {
      normalizePath(path, winslash = "/", mustWork = FALSE)
    }
  }, character(1))
  indexes = which(tolower(dll_paths) == tolower(library_path))
  if (length(indexes) == 0L) {
    NULL
  } else {
    dlls[[indexes[1]]]
  }
}


dss_library_is_loaded = function(library_path) {
  !is.null(dss_find_loaded_library(library_path))
}