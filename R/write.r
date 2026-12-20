#' Delete DSS Records
#'
#' Delete records from a DSS file.
#'
#' @inheritParams dss_squeeze
#' @inheritParams dss_parts_split
#' @param full If `TRUE`, delete all D-part blocks matching the other path
#'   parts. If `FALSE`, delete only the record matching the complete path.
#' @param squeeze If `TRUE`, squeeze the file after deleting records.
#'
#' @seealso [dss_catalog()] [dss_squeeze()]
#' @export
dss_delete <- function(filename, path, full = TRUE, squeeze = FALSE) {
  assert_path_format(path)
  if (length(path) == 0L) {
    stop("'path' must contain at least one DSS pathname.", call. = FALSE)
  }
  if (!is.logical(full) || length(full) != 1L || is.na(full)) {
    stop("Argument 'full' must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.logical(squeeze) || length(squeeze) != 1L || is.na(squeeze)) {
    stop("Argument 'squeeze' must be TRUE or FALSE.", call. = FALSE)
  }

  paths <- dss_catalog(filename, pattern = "*", condensed = FALSE)
  if (length(paths) == 0L) {
    stop("Could not find pathname ", path[[1L]], call. = FALSE)
  }
  catalog_parts <- dss_parts_split(paths)
  requested_parts <- dss_parts_split(path)
  compared_parts <- c("A", "B", "C", "E", "F")
  if (!full) {
    compared_parts <- DSS_PARTS
  }
  matched <- rep(FALSE, length(paths))
  for (i in seq_along(path)) {
    same_parts <- rep(TRUE, length(paths))
    for (part in compared_parts) {
      same_parts <- same_parts &
        tolower(catalog_parts[[part]]) == tolower(requested_parts[[part]][i])
    }
    matched <- matched | same_parts
  }
  delete_paths <- paths[matched]
  if (length(delete_paths) == 0L) {
    stop(
      "Could not find pathname ",
      paste(path, collapse = ", "),
      call. = FALSE
    )
  }

  handle <- dss_file(filename)
  for (delete_path in delete_paths) {
    status <- dss_file_delete_cpp(
      handle,
      delete_path,
      dss_lib_symbol("hec_dss_delete")
    )
    if (status != 0L) {
      stop(
        "Could not delete DSS record ",
        delete_path,
        " (HEC-DSS status ",
        status,
        ").",
        call. = FALSE
      )
    }
  }
  if (squeeze) {
    dss_squeeze(filename)
  }
  invisible(TRUE)
}

#' Infer an R Object's DSS Container
#'
#' Classify a supported grid object or data frame as a grid, time series, or
#' paired-data container.
#'
#' @param x R object to classify.
#' @return One of `"grid"`, `"timeseries"`, or `"paired"`.
#' @keywords internal
dss_guess_container <- function(x) {
  if (
    inherits(x, c("SpatRaster", "RasterLayer", "RasterStack", "RasterBrick"))
  ) {
    return("grid")
  }
  if (!is.data.frame(x) || ncol(x) < 2L) {
    stop("'x' must be a data frame with at least two columns.", call. = FALSE)
  }
  if (inherits(x[[1L]], "POSIXct")) {
    "timeseries"
  } else {
    "paired"
  }
}


#' Write DSS Records
#'
#' Write a regular or irregular time series, or paired data, to a DSS file.
#'
#' @param x A data frame containing a time series or paired data. The
#'   `dss_attributes` attribute must contain the metadata required for the
#'   corresponding record type.
#' @inheritParams dss_squeeze
#' @param path The DSS path to write. Time-series timestamps must match the
#'   interval specified in its E part; irregular intervals must use an
#'   `IR-*` E part.
#'
#' @details Grid writing is not implemented. Missing numeric values are stored
#'   using the DSS missing-value sentinel.
#'
#' @seealso [dss_read()] [dss_catalog()]
#' @export
dss_write <- function(x, filename, path) {
  assert_path_format(path)
  if (length(path) != 1L) {
    stop("'path' must be a single DSS pathname.", call. = FALSE)
  }
  container <- dss_guess_container(x)
  if (identical(container, "grid")) {
    stop("Grid writing is not implemented.", call. = FALSE)
  }

  path_parts <- dss_parts_split(path)
  handle <- dss_file(filename)
  if (identical(container, "timeseries")) {
    dss_write_timeseries(handle, x, path, path_parts)
  } else {
    dss_write_paired(handle, x, path, path_parts)
  }
  invisible(TRUE)
}

#' Validate and Retrieve Write Metadata
#'
#' Validate an object's DSS metadata against the fields required for the
#' requested record type.
#'
#' @param x Data frame carrying a `dss_attributes` list.
#' @param required Character vector of required metadata names.
#' @return The validated metadata list.
#' @keywords internal
dss_write_attributes <- function(x, required) {
  optional <- dss_attribute_requirements(x)$optional
  dss_validate_attributes(dss_attributes(x), required, optional)
}

#' Write a DSS Time Series
#'
#' Validate time-series structure and metadata, prepare timestamps and
#' missing values, then store a regular or irregular series through the
#' native API.
#'
#' @param handle Native DSS file handle.
#' @param x Two-column time-series data frame.
#' @param path DSS pathname.
#' @param path_parts Data frame containing the pathname's six parts.
#' @return `TRUE`, invisibly, on success; errors if validation or storage
#'   fails.
#' @keywords internal
dss_write_timeseries <- function(handle, x, path, path_parts) {
  if (ncol(x) != 2L || !is.numeric(x[[2L]])) {
    stop(
      "A time series must have a datetime column and one numeric ",
      "value column.",
      call. = FALSE
    )
  }
  attributes <- dss_write_attributes(x, c("type", "units"))
  type <- toupper(attributes$type)
  if (!(type %in% TSC_TYPES)) {
    stop(
      "Unsupported DSS time-series type '",
      attributes$type,
      "'.",
      call. = FALSE
    )
  }
  interval <- toupper(path_parts$E)
  if (!(interval %in% TSC_INTERVALS)) {
    stop(
      "Unsupported DSS time-series interval '",
      path_parts$E,
      "'.",
      call. = FALSE
    )
  }

  datetimes <- format_datetimes(x[[1L]])
  if (length(datetimes) == 0L) {
    stop("Cannot write an empty time series.", call. = FALSE)
  }
  datetime_seconds <- as.double(datetimes)
  if (any(diff(datetime_seconds) <= 0)) {
    stop(
      "Time-series timestamps must be strictly increasing and unique.",
      call. = FALSE
    )
  }

  values <- na_to_dss_missing(as.double(x[[2L]]))
  timezone <- attr(datetimes, "tzone", exact = TRUE)
  if (is.null(timezone) || is.na(timezone) || !nzchar(timezone)) {
    timezone <- DSS_TIMEZONE
  }
  regular <- !grepl("^IR-", interval)
  if (regular) {
    if (length(datetime_seconds) > 1L) {
      expected <- dss_expected_interval_seconds(interval)
      actual <- diff(datetime_seconds)
      if (
        any(
          !vapply(
            actual,
            function(value) {
              any(abs(value - expected) < 1e-6)
            },
            logical(1)
          )
        )
      ) {
        stop(
          "Time-series timestamps do not match the DSS interval '",
          interval,
          "'.",
          call. = FALSE
        )
      }
    }
    start_date <- format(datetimes[[1L]], "%d%b%Y", tz = timezone)
    start_time <- format(datetimes[[1L]], "%H:%M:%S", tz = timezone)
    status <- dss_file_ts_store_regular_cpp(
      handle,
      path,
      start_date,
      start_time,
      values,
      integer(),
      0L,
      attributes$units,
      type,
      timezone,
      DSS_STORE_FLAG_REGULAR[["replace"]],
      dss_lib_symbol("hec_dss_tsStoreRegular")
    )
  } else {
    irregular_origin <- as.POSIXct(
      "1900-01-01 00:00:00",
      format = "%Y-%m-%d %H:%M:%S",
      tz = timezone
    )
    timestamps <- datetime_seconds - as.double(irregular_origin)
    if (
      any(!is.finite(timestamps)) ||
        any(abs(timestamps - round(timestamps)) > 1e-6)
    ) {
      stop(
        "Irregular time-series timestamps must have whole-second ",
        "precision.",
        call. = FALSE
      )
    }
    whole_seconds <- round(timestamps)
    granularity <- if (
      all(whole_seconds %% 60 == 0) &&
        max(abs(whole_seconds)) %/% 60 <= .Machine$integer.max
    ) {
      60L
    } else {
      1L
    }
    time_values <- whole_seconds / granularity
    if (any(abs(time_values) > .Machine$integer.max)) {
      stop(
        "Irregular time-series timestamps exceed the native DSS time ",
        "range.",
        call. = FALSE
      )
    }
    status <- dss_file_ts_store_irregular_cpp(
      handle,
      path,
      "01Jan1900",
      as.integer(time_values),
      granularity,
      values,
      integer(),
      0L,
      attributes$units,
      type,
      timezone,
      DSS_STORE_FLAG_IRREGULAR[["replace"]],
      dss_lib_symbol("hec_dss_tsStoreIrregular")
    )
  }
  if (status != 0L) {
    stop(
      "Could not write DSS time series (HEC-DSS status ",
      status,
      ").",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

#' Get Expected DSS Interval Durations
#'
#' Return the permitted elapsed-time durations for a regular DSS interval,
#' including the possible calendar lengths of monthly and yearly intervals.
#'
#' @param interval Regular DSS interval string.
#' @return Numeric vector of permitted durations in seconds.
#' @keywords internal
dss_expected_interval_seconds <- function(interval) {
  if (interval == "1MON") {
    return(c(28L, 29L, 30L, 31L) * 86400)
  }
  if (interval == "SEMI-MONTH") {
    return(c(14L, 15L, 16L) * 86400)
  }
  if (interval == "TRI-MONTH") {
    return(c(9L, 10L, 11L) * 86400)
  }
  if (interval == "1YEAR") {
    return(c(365L, 366L) * 86400)
  }
  dss_interval_seconds(interval)
}

#' Write DSS Paired Data
#'
#' Validate paired-data values and metadata, prepare DSS missing values and
#' curve labels, then store the record through the native API.
#'
#' @param handle Native DSS file handle.
#' @param x Numeric paired-data data frame.
#' @param path DSS pathname.
#' @param path_parts Data frame containing the pathname's six parts.
#' @return `TRUE`, invisibly, on success; errors if validation or storage
#'   fails.
#' @keywords internal
dss_write_paired <- function(handle, x, path, path_parts) {
  if (!all(vapply(x, is.numeric, logical(1)))) {
    stop("Paired-data ordinates and values must all be numeric.", call. = FALSE)
  }
  attributes <- dss_write_attributes(
    x,
    c("xtype", "ytype", "xunits", "yunits")
  )
  parameters <- strsplit(path_parts$C, "-", fixed = TRUE)[[1L]]
  if (length(parameters) < 2L) {
    stop(
      "Paired-data pathnames must have two parameters in the C part.",
      call. = FALSE
    )
  }

  number_curves <- ncol(x) - 1L
  curve_names <- names(x)[-1L]
  default_label <- paste(parameters[-1L], collapse = "-")
  default_labels <- grepl(
    paste0("^", default_label, "(_[0-9]+)*$"),
    curve_names,
    ignore.case = TRUE
  )
  labels <- if (all(default_labels)) character() else curve_names
  ordinates <- na_to_dss_missing(as.double(x[[1L]]))
  values <- na_to_dss_missing(as.double(as.matrix(x[-1L])))
  status <- dss_file_pd_store_cpp(
    handle,
    path,
    ordinates,
    values,
    as.integer(number_curves),
    attributes$xunits,
    attributes$xtype,
    attributes$yunits,
    attributes$ytype,
    labels,
    DSS_TIMEZONE,
    dss_lib_symbol("hec_dss_pdStore")
  )
  if (status != 0L) {
    stop(
      "Could not write DSS paired data (HEC-DSS status ",
      status,
      ").",
      call. = FALSE
    )
  }
  invisible(TRUE)
}
