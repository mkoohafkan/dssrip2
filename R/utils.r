#' Convert Native DSS Time Values
#'
#' Convert native DSS time values to POSIXct
#'
#' @param times Integer time values returned by the native DSS API.
#' @param info A list containing `julian_base_date` and
#'   `time_granularity_seconds`, and optionally `time_zone`.
#' @return A POSIXct vector.
#'
#' @keywords internal
dss_times_to_posix <- function(times, info) {
  if (!is.list(info)) {
    stop("'info' must be a list of native DSS time metadata.", call. = FALSE)
  }
  required <- c("julian_base_date", "time_granularity_seconds")
  missing <- setdiff(required, names(info))
  if (length(missing) > 0L) {
    stop(
      "Missing native DSS time metadata: ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }
  if (!is.numeric(times)) {
    stop("'times' must be numeric.", call. = FALSE)
  }

  julian_base_date <- info[["julian_base_date"]]
  granularity <- info[["time_granularity_seconds"]]
  if (
    !is.numeric(julian_base_date) ||
      !is.numeric(granularity) ||
      length(julian_base_date) != 1L ||
      is.na(julian_base_date) ||
      !is.finite(julian_base_date) ||
      length(granularity) != 1L ||
      is.na(granularity) ||
      !is.finite(granularity) ||
      (length(times) > 0L && granularity <= 0)
  ) {
    stop("Invalid native DSS time metadata.", call. = FALSE)
  }

  timezone <- info[["time_zone"]]
  if (
    is.null(timezone) ||
      length(timezone) != 1L ||
      is.na(timezone) ||
      !nzchar(timezone)
  ) {
    timezone <- DSS_TIMEZONE
  }
  seconds <- julian_base_date * 86400 + as.double(times) * granularity
  as.POSIXdss(seconds, origin = DSS_ORIGIN, tz = timezone)
}


#' DSS Time Zone
#'
#' Convert a DSS timezone offset to an R timezone.
#'
#' @param tzoffset A timezone offset in milliseconds.
#' @return An R timezone string in format "Etc/GMT*".
#'
#' @keywords internal
dss_timezone <- function(tzoffset) {
  if (!isTRUE(nzchar(tzoffset))) {
    tzoffset <- 0L
  } else if ((tzoffset %% 3600000L) > 0L) {
    warning(
      "timezone offset is fractional hours. ",
      "Defaulting to ",
      DSS_TIMEZONE,
      ".",
      call. = FALSE
    )
    tzoffset <- 0L
  }
  offset_hours <- tzoffset %/% 3600000L
  tzsign <- ifelse(offset_hours > 0L, "-", "+")
  paste0("Etc/GMT", tzsign, abs(offset_hours))
}


#' Format Datetimes
#'
#' Helper function to format datetimes.
#'
#' @param x A vector to be coerced to datetimes
#' @return A vector of datetimes.
#'
#' @keywords internal
format_datetimes <- function(x) {
  if (inherits(x, "POSIXdss")) {
    x <- as.POSIXct(x)
  }

  if (!inherits(x, "POSIXct")) {
    warning(
      "Converting supplied timestamps to 'POSIXct' class, ",
      "using default timezone ",
      DSS_TIMEZONE,
      call. = FALSE
    )
    fx <- as.POSIXct(x, tz = DSS_TIMEZONE)
  } else if (!nzchar(attr(x, "tzone"))) {
    warning(
      "No timezone specified for supplied timestamps, ",
      "using ",
      DSS_TIMEZONE,
      call. = FALSE
    )
    fx <- as.POSIXct(format(x), tz = DSS_TIMEZONE)
  } else {
    fx <- x
  }
  if (anyNA(fx)) {
    stop(
      "Supplied timestamps contain or were coerced to NA. ",
      "Cannot write time series to DSS",
      call. = FALSE
    )
  }
  fx
}


#' Fill NA Values
#'
#' Fill NA values with the previous (or following) value.
#'
#' @param v A vector.
#' @param forward If `TRUE`, fill starting from first to last element,
#'   If `FALSE`, fill in from last to first element.
#' @return The vector `v`, with NA values filled.
#'
#' @export
na_fill <- function(v, forward = TRUE) {
  if (!forward) {
    dir_fun <- rev
  } else {
    dir_fun <- identity
  }
  v <- dir_fun(v)
  i <- c(TRUE, !is.na(v[-1]))
  dir_fun(v[i][cumsum(i)])[seq_along(v)]
}

#' Convert DSS missing values
#'
#' Convert between the DSS missing-value sentinel and R `NA`.
#'
#' @param values A numeric vector.
#' @param missing The DSS missing-value sentinel to use.
#' @return The vector with DSS sentinels converted to `NA`, or `NA` values
#'   converted to the DSS sentinel.
#'
#' @keywords internal
dss_missing_to_na <- function(values, missing = DSS_MISSING_VALUE) {
  if (
    !is.numeric(values) ||
      !is.numeric(missing) ||
      length(missing) != 1L ||
      is.na(missing) ||
      !is.finite(missing)
  ) {
    stop("'values' and 'missing' must be numeric.", call. = FALSE)
  }
  values[!is.na(values) & values == missing] <- NA_real_
  values
}

#' @rdname dss_missing_to_na
#'
#' @keywords internal
na_to_dss_missing <- function(values, missing = DSS_MISSING_VALUE) {
  if (
    !is.numeric(values) ||
      !is.numeric(missing) ||
      length(missing) != 1L ||
      is.na(missing) ||
      !is.finite(missing)
  ) {
    stop("'values' and 'missing' must be numeric.", call. = FALSE)
  }
  values[is.na(values)] <- missing
  values
}
