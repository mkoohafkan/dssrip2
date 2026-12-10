hecCLibraryConnectionDB <- new.env()


#' @rdname dss_connect
#' @export
dss_check_connection <- function() {
  library_path <- hecCLibraryConnectionDB$DSS_LIBRARY_PATH
  if (is.null(library_path) || !dss_library_is_loaded(library_path)) {
    stop(
      "HEC-DSS C library is not loaded. ",
      "Call dss_connect() first.",
      call. = FALSE
    )
  }
  invisible()
}


#' @rdname dss_connect
#' @export
dss_require <- function(dss_home = getOption("dss.lib")) {
  result <- try(dss_connect(dss_home), silent = TRUE)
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
#'   loaded for the lifetime of the R session. After loading it,
#'   `dss_connect()` applies the global message level from the
#'   `dss.messagelevel` option, defaulting to `2`. Set
#'   `options(dss.autoconnect = TRUE)` before attaching the package to load an
#'   installed library automatically. The configured `dss.lib` directory is
#'   used when set; otherwise the default installation directory is checked.
#'   If the library is not found, the package still attaches and prints a
#'   startup message. This option does not download the library.
#'
#' @seealso [dss_install_libs()]
#' @rdname dss_connect
#' @export
dss_connect <- function(dss_home = getOption("dss.lib")) {
  platform <- dss_lib_platform()
  if (is.null(dss_home)) {
    dss_home <- dss_lib_default_dir()
  }
  if (length(dss_home) != 1L || is.na(dss_home) || !nzchar(dss_home)) {
    stop("'dss_home' must be a single directory path.", call. = FALSE)
  }
  if (!dir.exists(dss_home)) {
    stop("HEC-DSS library directory does not exist: ", dss_home, call. = FALSE)
  }

  library_path <- normalizePath(
    file.path(dss_home, platform$library),
    winslash = "/",
    mustWork = TRUE
  )

  current_path <- hecCLibraryConnectionDB$DSS_LIBRARY_PATH
  if (!is.null(current_path) && dss_library_is_loaded(current_path)) {
    if (!identical(tolower(current_path), tolower(library_path))) {
      stop(
        "A different HEC-DSS C library is already loaded from ",
        current_path,
        ". Restart R to switch libraries.",
        call. = FALSE
      )
    }
  } else {
    dll_info <- dss_find_loaded_library(library_path)
    if (is.null(dll_info)) {
      dll_info <- tryCatch(
        dyn.load(
          library_path,
          local = TRUE,
          now = TRUE,
          DLLpath = dirname(library_path)
        ),
        error = function(e) {
          stop(
            "Could not load HEC-DSS C library at ",
            library_path,
            ": ",
            conditionMessage(e),
            call. = FALSE
          )
        }
      )
    }

    assign("DSS_LIBRARY_PATH", library_path, hecCLibraryConnectionDB)
    assign("DSS_LIBRARY", dll_info, hecCLibraryConnectionDB)
  }

  dss_message_level(getOption("dss.messagelevel", 2L))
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
dss_api_version <- function() {
  dss_file_api_version_cpp(dss_lib_symbol("hec_dss_api_version"))
}

#' Set DSS Message Level
#'
#' Set the global message verbosity of the loaded HEC-DSS library.
#'
#' @param message_level An integer from 0 to 15.
#' @return Invisibly returns `TRUE` when the message level is set.
#' @details The HEC-DSS compatibility setting maps values 0 to 15 onto
#'   message levels: 0 suppresses all messages (not guaranteed and
#'   discouraged), 1 shows critical errors, 2-3 produce terse output, 4 is
#'   the general/default level, 5-10 enable user diagnostics, 11-12 enable
#'   internal diagnostics, and 13-15 enable full internal diagnostics.
#'   The setting is global to the loaded library and remains in effect for
#'   subsequent DSS operations; it does not need to be reapplied per call.
#'   `dss_connect()` applies the `dss.messagelevel` option, defaulting to 2.
#' @export
dss_message_level <- function(message_level) {
  if (
    !is.numeric(message_level) ||
      is.complex(message_level) ||
      length(message_level) != 1L ||
      is.na(message_level) ||
      !is.finite(message_level) ||
      message_level != trunc(message_level) ||
      message_level < 0 ||
      message_level > 15
  ) {
    stop(
      "'message_level' must be a whole number between 0 and 15.",
      call. = FALSE
    )
  }

  status <- dss_file_set_message_level_cpp(
    as.integer(message_level),
    dss_lib_symbol("hec_dss_set_value")
  )
  if (status != 0L) {
    stop(
      "Could not set DSS message level (HEC-DSS status ",
      status,
      ").",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

#' Find a Loaded HEC-DSS Library
#'
#' Match a normalized library path against DLLs loaded in the current R
#' process.
#'
#' @param library_path Path to the HEC-DSS library.
#' @return The matching `DLLInfo` object, or `NULL` if it is not loaded.
#' @keywords internal
dss_find_loaded_library <- function(library_path) {
  dlls <- getLoadedDLLs()
  dll_paths <- vapply(
    dlls,
    function(dll) {
      path <- dll[["path"]]
      if (is.null(path) || !nzchar(path)) {
        ""
      } else {
        normalizePath(path, winslash = "/", mustWork = FALSE)
      }
    },
    character(1)
  )
  indexes <- which(tolower(dll_paths) == tolower(library_path))
  if (length(indexes) == 0L) {
    NULL
  } else {
    dlls[[indexes[1]]]
  }
}

#' Check Whether a HEC-DSS Library Is Loaded
#'
#' Test whether the specified library path is already loaded in this R
#' process.
#'
#' @param library_path Path to the HEC-DSS library.
#' @return `TRUE` if the library is loaded; otherwise `FALSE`.
#' @keywords internal
dss_library_is_loaded <- function(library_path) {
  !is.null(dss_find_loaded_library(library_path))
}
