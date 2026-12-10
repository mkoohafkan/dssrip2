#' DSS File Store
#'
#' The `dssrip2` file store manages native DSS file handles.
#'
#' @details The file store caches open native file handles by normalized file
#'   path and provides four methods:
#'   - `get()`: Retrieve a DSS file handle from the store.
#'   - `set()`: Create a DSS file handle and add it to the store.
#'   - `drop()`: Close and remove a DSS file handle from the store.
#'   - `list()`: List the DSS file handle names in the store.
#'
#' @keywords internal
.file_store <- function() {
  .file_list <- list()

  list(
    get = function(filepath) {
      .file_list[[filepath]]
    },
    set = function(filepath) {
      if (is.null(.file_list[[filepath]])) {
        .file_list[[filepath]] <<- dss_open_file(filepath)
      }
      invisible(.file_list[[filepath]])
    },
    drop = function(filepath) {
      handle <- .file_list[[filepath]]
      if (!is.null(handle)) {
        status <- dss_file_close_cpp(handle)
        .file_list[[filepath]] <<- NULL
        if (status != 0L) {
          stop(
            "Could not close DSS file ",
            filepath,
            " (HEC-DSS status ",
            status,
            ").",
            call. = FALSE
          )
        }
      }
      invisible()
    },
    list = function() {
      names(.file_list)
    }
  )
}
.store <- .file_store()

#' Open a Native DSS File
#'
#' Open a file through the HEC-DSS C API and translate the DSS 6 status into
#' an actionable conversion error.
#'
#' @param filename Normalized DSS file path.
#' @return An external pointer to the native DSS file handle.
#' @keywords internal
dss_open_file <- function(filename) {
  assert_dss_connected()
  tryCatch(
    dss_file_open_cpp(
      filename,
      dss_lib_symbol("hec_dss_open"),
      dss_lib_symbol("hec_dss_close")
    ),
    error = function(e) {
      if (grepl("HEC-DSS status -700", conditionMessage(e), fixed = TRUE)) {
        stop(
          "Could not open DSS file ",
          filename,
          ": DSS 6 files are ",
          "not supported by the HEC-DSS C library. Convert the file to ",
          "DSS 7 with HEC-DSSVue.",
          call. = FALSE
        )
      }
      stop(e)
    }
  )
}

#' Resolve a HEC-DSS Library Symbol
#'
#' Resolve an exported C API symbol from the currently connected HEC-DSS
#' library.
#'
#' @param name Native symbol name.
#' @return An external pointer to the native symbol address.
#' @keywords internal
dss_lib_symbol <- function(name) {
  assert_dss_connected()
  tryCatch(
    getNativeSymbolInfo(
      name,
      PACKAGE = hecCLibraryConnectionDB$DSS_LIBRARY
    )[["address"]],
    error = function(e) {
      stop(
        "Could not resolve HEC-DSS function ",
        name,
        ": ",
        conditionMessage(e),
        call. = FALSE
      )
    }
  )
}


#' Normalize DSS File Path
#'
#' Normalize a DSS file path. A wrapper for [base::normalizePath()]
#'   with winslash set to `"/"`.
#'
#' @param filename A DSS file path.
#' @param exists If `TRUE`, assert that the DSS file exists.
#' @return A normalized file path.
#'
#' @details This function attempts to strictly resolve file paths
#'   by traversing the file path back to the deepest existing
#'   directory, in order to resolve potential issues with directory
#'   names (e.g., differences in letter case).
#'
#' @keywords internal
normalize_path <- function(filename, exists) {
  sep <- "/"
  filename <- gsub("\\\\", sep, filename)
  if (exists || file.exists(filename)) {
    normalizePath(filename, winslash = sep, mustWork = TRUE)
  } else if (dirname(filename) == filename) {
    file.path(dirname(filename), basename(filename), fsep = sep)
  } else {
    normalizePath(
      file.path(
        Recall(dirname(filename), exists),
        basename(filename),
        fsep = sep
      ),
      winslash = sep,
      mustWork = exists
    )
  }
}


#' DSS File Handle
#'
#' Retrieve a cached native DSS file handle. Opening a file creates it if it
#' does not exist; only DSS 7 files can be opened by the HEC-DSS C API.
#'
#' @inheritParams normalize_path
#' @return An external pointer to a native DSS file handle.
#'
#' @keywords internal
dss_file <- function(filename, exists = TRUE) {
  filename <- normalize_path(filename, exists)
  if (!(filename %in% .store$list())) {
    .store$set(filename)
  }
  .store$get(filename)
}


#' Create Empty DSS File.
#'
#' Create an empty DSS 7 file.
#'
#' @inheritParams dss_file
#' @param version The DSS version. The native HEC-DSS library supports DSS 7.
#'
#' @export
dss_create <- function(filename, version = 7L) {
  assert_dss_connected()
  version_number <- suppressWarnings(as.numeric(version))
  if (
    length(version_number) != 1L ||
      is.na(version_number) ||
      !is.finite(version_number) ||
      version_number != 7
  ) {
    stop(
      "Only DSS version 7 is supported by the HEC-DSS C library.",
      call. = FALSE
    )
  }
  if (file.exists(filename)) {
    stop("File ", filename, " already exists.", call. = FALSE)
  }
  if (!dir.exists(dirname(filename))) {
    stop("Directory ", dirname(filename), " does not exist.", call. = FALSE)
  }
  dss_file(filename, exists = FALSE)
  invisible(TRUE)
}


#' Squeeze a DSS File
#'
#' Compress a DSS file to remove deleted or overwritten data.
#'
#' @param filename A DSS file path.
#'
#' @export
dss_squeeze <- function(filename) {
  filename <- normalize_path(filename, exists = TRUE)
  dss_file(filename)

  # The C API's squeeze operation accepts a path and opens the file itself.
  .store$drop(filename)
  on.exit(.store$set(filename), add = TRUE)
  status <- dss_file_squeeze_cpp(
    filename,
    dss_lib_symbol("hec_dss_squeeze")
  )
  if (status != 0L) {
    stop(
      "Could not squeeze DSS file ",
      filename,
      " (HEC-DSS status ",
      status,
      ").",
      call. = FALSE
    )
  }
  invisible(TRUE)
}


#' DSS File Version
#'
#' Get the DSS file version.
#'
#' @param filename A DSS file path.
#' @return An integer version number.
#'
#' @export
dss_version <- function(filename) {
  dss_file(filename, exists = TRUE)
  7L
}


#' DSS File Conversion
#'
#' Attempt to convert between DSS file versions.
#'
#' @param filename A DSS file path.
#' @param to The destination file path or version.
#'
#' @details The HEC-DSS C API used by this package supports DSS 7 only and
#'   does not provide file-version conversion. Use HEC-DSSVue to convert DSS
#'   files.
#'
#' @export
dss_convert <- function(filename, to) {
  stop(
    "DSS version conversion is not supported by the HEC-DSS C API. ",
    "Use HEC-DSSVue to convert DSS files.",
    call. = FALSE
  )
}


#' Close DSS File
#'
#' Close a DSS file. Closing files explicitly is optional; the package closes
#' cached handles when detached, and external-pointer finalizers provide a
#' fallback.
#'
#' @param filename A DSS file path.
#'
#' @export
dss_close <- function(filename) {
  filename <- normalize_path(filename, exists = TRUE)
  if ((filename %in% .store$list())) {
    .store$drop(filename)
  } else {
    warning("File ", filename, " is already closed.", call. = FALSE)
  }
  invisible(TRUE)
}

#' @rdname dss_close
#'
#' @export
dss_close_all <- function() {
  all_files <- .store$list()
  lapply(all_files, .store$drop)
  invisible(TRUE)
}
