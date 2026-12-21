#' Determine record type from integer designation
#'
#' @param data_type An integer data type.
#' @return A string.
#'
#' @keywords internal
check_data_type <- function(data_type) {
  data_type <- as.integer(data_type)
  if (!(data_type %in% DSS_DATA_TYPES)) {
    stop("Data type not recognized.")
  }
  names(DSS_DATA_TYPES)[data_type == DSS_DATA_TYPES]
}


#' Convert a DSS time range to numeric values
#'
#' @param range A list containing `first_julian`, `first_seconds`,
#'   `last_julian`, and `last_seconds`.
#' @return A numeric vector of length 2, representing the
#'   start and end of the time range.
#' @keywords internal
range_to_numeric <- function(range) {
  c(
    range[["first_julian"]] + range[["first_seconds"]] / 86400,
    range[["last_julian"]] + range[["last_seconds"]] / 86400
  )
}


#' Determine record type group from integer designation
#'
#' @param data_type An integer data type.
#' @return A string.
#'
#' @keywords internal
check_data_type_group <- function(data_type) {
  switch(
    check_data_type(data_type),
    "Regular-interval time series" = "time series",
    "Regular-interval time series pattern" = "time series",
    "Regular-interval time series doubles" = "time series",
    "Irregular-interval time series" = "time series",
    "Irregular-interval time series pattern" = "time series",
    "Irregular-interval time series doubles" = "time series",
    "Paired Data" = "paired data",
    "Paired Data doubles" = "paired data",
    "Text Data" = "text data",
    "Gridded - Undefined grid with time" = "gridded data",
    "Gridded - Undefined grid" = "gridded data",
    "Gridded - HRAP grid with time reference" = "gridded data",
    "Gridded - HRAP grid" = "gridded data",
    "Gridded - Albers with time reference" = "gridded data",
    "Gridded - Albers" = "grid data",
    "Gridded - SHG with time reference" = "gridded data",
    "Gridded - SHG" = "gridded data"
  )
}


#' Read data from a DSS file
#'
#' @param filename Name of the DSS file.
#' @param path A DSS pathname or a set of pathnames identifying the same
#'   record series.
#' @return A data frame for time-series or paired data, or a \code{SpatRaster}
#'   for grid data.
#' @export
dss_read <- function(filename, path) {
  if (length(path) == 0L) {
    stop("At least one DSS pathname must be supplied.", call. = FALSE)
  }

  assert_path_format(path)
  if (length(unique(dss_parts_replace(path, list(D = "")))) > 1L) {
    stop(
      "Multiple paths detected. Only single or ",
      "condensed paths are supported."
    )
  } else {
    path <- path[[1L]]
  }

  handle <- dss_file(filename)
  data_type <- dss_file_data_type_cpp(
    handle,
    path,
    dss_lib_symbol("hec_dss_dataType")
  )

  data_type_group <- check_data_type_group(data_type)

  if (data_type_group == "time series") {
    dss_read_timeseries(handle, path)
  } else if (data_type_group == "paired data") {
    dss_read_paired(handle, path)
  } else if (data_type_group == "gridded data") {
    dss_read_grid(handle, path)
  } else {
    stop(
      sprintf("DSS record type %d is not supported by dss_read().", data_type),
      call. = FALSE
    )
  }
}

#' Read a DSS Time Series
#'
#' Retrieve a regular or irregular time series for a validated DSS handle
#' and pathname, convert its timestamps and missing values, and attach
#' record metadata.
#'
#' @param handle Native DSS file handle.
#' @param path A single DSS pathname.
#' @return A data frame with `datetime` and value columns.
#' @keywords internal
dss_read_timeseries <- function(handle, path) {
  range <- dss_file_ts_range_cpp(
    handle,
    path,
    as.integer(TRUE),
    dss_lib_symbol("hec_dss_tsGetDateTimeRange")
  )
  range_strings <- dss_ts_range_strings(range)
  path_parts <- dss_parts_split(path)
  interval_seconds <- dss_interval_seconds(path_parts$E)
  array_size <- -1L

  if (path_parts[["D"]] == "*") {
    # full set, continue
  } else if (grepl("^[0-9]{2}[A-z]{3}[0-9]{4}$", path_parts[["D"]])) {
    date_julian <- dss_date_to_julian_cpp(
      path_parts[["D"]],
      dss_lib_symbol("hec_dss_dateToJulian")
    )
    new_range <- list(
      first_julian = date_julian,
      first_seconds = 86400L,
      last_julian = date_julian,
      last_seconds = 86400L
    )
    # CHECK RANGE
    range_strings <- dss_ts_range_strings(new_range)
    path <- dss_parts_replace(path, list(D = "*"))
  } else if (
    grepl(
      "^[0-9]{2}[A-z]{3}[0-9]{4}\\s*-\\s*[0-9]{2}[A-z]{3}[0-9]{4}$",
      path_parts[["D"]]
    )
  ) {
    dates <- unlist(strsplit(path_parts[["D"]], "\\s*-\\s*"))
    julians <- sapply(
      dates,
      dss_date_to_julian_cpp,
      date_symbol = dss_lib_symbol("hec_dss_dateToJulian")
    )
    new_range <- list(
      first_julian = julians[[1]],
      first_seconds = 86400L,
      last_julian = julians[[2]],
      last_seconds = 86400L
    )
    range_strings <- dss_ts_range_strings(new_range)
  } else {
    # continue
  }

  if (!is.na(interval_seconds)) {
    elapsed_seconds <-
      (range$last_julian - range$first_julian) *
      86400 +
      range$last_seconds -
      range$first_seconds
    number_periods <- round(elapsed_seconds / interval_seconds)
    if (
      !is.finite(number_periods) ||
        number_periods < 0 ||
        number_periods >= .Machine$integer.max
    ) {
      stop(
        "Could not determine a valid time-series array size.",
        call. = FALSE
      )
    }
    array_size <- as.integer(number_periods + 1)
  }

  result <- dss_file_ts_retrieve_cpp(
    handle,
    path,
    range_strings$start_date,
    range_strings$start_time,
    range_strings$end_date,
    range_strings$end_time,
    array_size,
    dss_lib_symbol("hec_dss_tsGetSizes"),
    dss_lib_symbol("hec_dss_tsRetrieve")
  )

  timezone <- result$time_zone
  if (is.na(timezone) || !nzchar(timezone)) {
    timezone <- DSS_TIMEZONE
  }
  time_values <- dss_times_to_posix(
    result$times,
    list(
      julian_base_date = result$julian_base_date,
      time_granularity_seconds = result$time_granularity_seconds,
      time_zone = timezone
    )
  )
  values <- result$values
  values[!is.na(values) & values == DSS_C_API_MISSING_VALUE] <-
    DSS_MISSING_VALUE
  values <- dss_missing_to_na(values)
  out <- data.frame(
    date = time_values,
    value = values,
    check.names = FALSE
  )
  names(out) <- c("datetime", tolower(path_parts$C))

  out <- dss_add_attributes(
    out,
    list(
      type = result$type,
      units = result$units
    )
  )

  out
}

#' Read DSS Paired Data
#'
#' Retrieve a paired-data record and construct a data frame with its
#' independent ordinate and one column per curve.
#'
#' @param handle Native DSS file handle.
#' @param path A single DSS pathname.
#' @return A numeric data frame with DSS metadata attached.
#' @keywords internal
dss_read_paired <- function(handle, path) {
  result <- dss_file_pd_retrieve_cpp(
    handle,
    path,
    dss_lib_symbol("hec_dss_pdRetrieveInfo"),
    dss_lib_symbol("hec_dss_pdRetrieve")
  )
  path_parts <- dss_parts_split(path)
  parameters <- strsplit(path_parts$C, "-", fixed = TRUE)[[1L]]
  if (length(parameters) < 2L) {
    stop(
      "Paired-data pathnames must have two parameters in the C part.",
      call. = FALSE
    )
  }

  number_curves <- result$number_curves
  ordinates <- dss_missing_to_na(result$ordinates)
  values <- dss_missing_to_na(result$values)
  curve_values <- matrix(
    values,
    nrow = length(ordinates),
    ncol = number_curves
  )

  y_names <- if (
    length(result$labels) == number_curves &&
      any(nzchar(result$labels))
  ) {
    ifelse(
      nzchar(result$labels),
      result$labels,
      if (number_curves > 1L) {
        paste0(parameters[[2L]], "_", seq_len(number_curves))
      } else {
        parameters[[2L]]
      }
    )
  } else {
    if (number_curves > 1L) {
      paste0(parameters[[2L]], "_", seq_len(number_curves))
    } else {
      parameters[[2L]]
    }
  }

  out <- data.frame(
    x = ordinates,
    as.data.frame(curve_values, check.names = FALSE),
    check.names = FALSE
  )
  names(out) <- tolower(c(parameters[[1L]], y_names))
  out <- dss_add_attributes(
    out,
    list(
      xparameter = parameters[[1L]],
      yparameter = paste(parameters[-1L], collapse = "-"),
      xtype = result$x_type,
      ytype = result$y_type,
      xunits = result$x_units,
      yunits = result$y_units
    )
  )
  out
}

#' Read a DSS Grid
#'
#' Retrieve a DSS grid, convert its cells and spatial reference to a
#' `terra::SpatRaster`, and attach grid metadata.
#'
#' @param handle Native DSS file handle.
#' @param path A single DSS pathname.
#' @return A `terra::SpatRaster`.
#' @keywords internal
dss_read_grid <- function(handle, path) {
  if (!requireNamespace("terra", quietly = TRUE)) {
    stop("The 'terra' package is required to read DSS grids.", call. = FALSE)
  }

  info <- dss_file_grid_retrieve_cpp(
    handle,
    path,
    dss_lib_symbol("hec_dss_gridRetrieve")
  )
  grid <- matrix(
    info$data,
    nrow = info$number_cells_x,
    ncol = info$number_cells_y
  )
  grid <- grid[, rev(seq_len(ncol(grid))), drop = FALSE]
  values <- dss_missing_to_na(as.vector(grid), info$null_value)
  xmin <- info$x_coord_zero + info$lower_left_cell_x * info$cell_size
  ymin <- info$y_coord_zero + info$lower_left_cell_y * info$cell_size

  raster <- terra::rast(
    nrows = info$number_cells_y,
    ncols = info$number_cells_x,
    vals = values,
    resolution = info$cell_size,
    extent = c(
      xmin,
      xmin + info$number_cells_x * info$cell_size,
      ymin,
      ymin + info$number_cells_y * info$cell_size
    )
  )

  srs <- info$srs_definition
  if (is.na(srs) || !nzchar(srs)) {
    srs <- info$srs_name
  }
  if (!is.na(srs) && nzchar(srs)) {
    terra::crs(raster) <- srs
  }

  path_parts <- dss_parts_split(path)
  names(raster) <- path_parts$C
  grid_time <- dss_parse_grid_datetime(
    if (info$is_interval != 0L) path_parts$E else path_parts$D
  )
  terra::time(raster) <- grid_time
  raster <- dss_add_attributes(
    raster,
    list(
      dataType = as.character(info$data_type),
      dataUnits = info$data_units,
      startTime = dss_parse_grid_datetime(path_parts$D),
      endTime = dss_parse_grid_datetime(path_parts$E)
    )
  )

  raster
}

#' Format a DSS Time Range for Retrieval
#'
#' Convert Julian-day and seconds endpoints returned by the native API to
#' DSS date and time strings.
#'
#' @param range A list containing first and last Julian dates and seconds.
#' @return A list of `start_date`, `start_time`, `end_date`, and `end_time`
#'   strings.
#' @keywords internal
dss_ts_range_strings <- function(range) {
  format_endpoint <- function(julian, seconds) {
    seconds <- as.integer(seconds)
    date <- julian + seconds %/% 86400L
    time_seconds <- seconds %% 86400L
    time <- sprintf(
      "%02d:%02d:%02d",
      time_seconds %/% 3600L,
      (time_seconds %% 3600L) %/% 60L,
      time_seconds %% 60L
    )
    list(
      date = format(as.Date(date, origin = DSS_ORIGIN), "%d%b%Y"),
      time = time
    )
  }

  start <- format_endpoint(range$first_julian, range$first_seconds)
  end <- format_endpoint(range$last_julian, range$last_seconds)
  list(
    start_date = start$date,
    start_time = start$time,
    end_date = end$date,
    end_time = end$time
  )
}

#' Convert a DSS Interval to Seconds
#'
#' Return the duration of a supported regular DSS interval. Irregular
#' `IR-*` intervals have no fixed duration and return `NA`.
#'
#' @param interval DSS E-part interval string.
#' @return An integer duration in seconds, or `NA_integer_` for an
#'   irregular interval.
#' @keywords internal
dss_interval_seconds <- function(interval) {
  intervals <- c(
    "1MIN" = 60,
    "2MIN" = 120,
    "3MIN" = 180,
    "4MIN" = 240,
    "5MIN" = 300,
    "6MIN" = 360,
    "10MIN" = 600,
    "12MIN" = 720,
    "15MIN" = 900,
    "20MIN" = 1200,
    "30MIN" = 1800,
    "1HOUR" = 3600,
    "2HOUR" = 7200,
    "3HOUR" = 10800,
    "4HOUR" = 14400,
    "6HOUR" = 21600,
    "8HOUR" = 28800,
    "12HOUR" = 43200,
    "1DAY" = 86400,
    "1WEEK" = 604800,
    "SEMI-MONTH" = 1296000,
    "1MON" = 2592000,
    "TRI-MONTH" = 864000,
    "1YEAR" = 31536000
  )
  interval <- toupper(interval)
  if (grepl("^IR-", interval)) {
    return(NA_integer_)
  }
  value <- unname(intervals[interval])
  if (length(value) == 0L || is.na(value)) {
    stop(
      sprintf("Unsupported DSS time-series interval '%s'.", interval),
      call. = FALSE
    )
  }
  as.integer(value)
}

#' Parse a DSS Grid Date-Time
#'
#' Parse the date-time representation used in DSS grid path parts.
#'
#' @param value A date-time string in `ddMmmYYYY:HHMM` form.
#' @return A `POSIXct` value in the package DSS timezone.
#' @keywords internal
dss_parse_grid_datetime <- function(value) {
  value <- trimws(value)
  result <- as.POSIXct(
    strptime(value, format = "%d%b%Y:%H%M", tz = DSS_TIMEZONE)
  )
  if (is.na(result)) {
    stop(
      sprintf("Could not parse DSS grid date/time '%s'.", value),
      call. = FALSE
    )
  }
  result
}
