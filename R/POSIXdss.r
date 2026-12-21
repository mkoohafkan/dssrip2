#' POSIXdss Date-Time Objects
#'
#' Create a `POSIXdss` date-time object, which inherits from
#' [POSIXct][base::DateTimeClasses] and uses the DSS end-of-day display
#' convention. Midnight is displayed as `24:00:00` on the preceding date;
#' for example, midnight on 2021-01-02 is displayed as
#' `"01Jan2021 24:00:00"`.
#'
#' The underlying timestamp is unchanged. This is a display convention only:
#' date-time calculations and comparisons use the stored `POSIXct` value.
#'
#' @param x A `POSIXct` object or an object coercible to `POSIXct`.
#' @inheritDotParams base::as.POSIXct
#'
#' @return `as.POSIXdss()` returns an object inheriting from
#'   `"POSIXdss"`, `"POSIXct"`, and `"POSIXt"`. `format.POSIXdss()` returns
#'   a character vector.
#'
#' @examples
#' x <- as.POSIXdss(
#'   c("2021-01-01 00:00:00", "2021-01-01 12:30:00"),
#'   tz = "UTC"
#' )
#' x
#'
#' @name POSIXdss
#' @aliases POSIXdss-class format.POSIXdss
#'@export
as.POSIXdss <- function(x, ...) {
  UseMethod("as.POSIXdss")
}


#' @rdname POSIXdss
#' @export
as.POSIXdss.default <- function(x, ...) {
  if (!inherits(x, "POSIXct")) {
    x <- as.POSIXct(x, ...)
  }
  class(x) <- c("POSIXdss", class(x))
  x
}


#' @rdname POSIXdss
#' @export
as.POSIXdss.character <- function(x, ...) {
  x <- gsub("^([0-9]{4}-[0-9]{2}-[0-9]{2})$", "\\1 24:00:00", x)
  as.POSIXdss.default(x, ...)
}


#' @rdname POSIXdss
#' @export
as.POSIXdss.Date <- function(x, ...) {
  as.POSIXdss.default(x + 1)
}


#' @rdname POSIXdss
#'
#' @param format The fixed display format, `"%d%b%Y %H:%M:%S"`.
#'   Other formats are not supported.
#' @inheritDotParams base::format.POSIXct
#' @export
format.POSIXdss <- function(x, format = "%d%b%Y %H:%M:%S", ...) {
  format <- match.arg(format)
  out <- NextMethod(format = format, ...)
  is_midnight <- grepl("00:00:00", out)
  prior_date <- format(as.Date(substr(out, 1, 9), "%d%b%Y") - 1, "%d%b%Y")

  ifelse(
    is_midnight,
    mapply(
      sub,
      pattern = "^.{9} 00:00:00",
      replacement = paste0(prior_date, " 24:00:00"),
      x = out,
      USE.NAMES = FALSE
    ),
    out
  )
}

#' @rdname POSIXdss
#'
#' @inheritParams base::seq.POSIXt
#' @export
seq.POSIXdss <- function(
  from,
  to,
  by,
  length.out = NULL,
  along.with = NULL,
  ...
) {
  result <- NextMethod()
  class(result) <- c("POSIXdss", class(result))
  result
}


#' @rdname POSIXdss
#'
#' @export
as.POSIXct.POSIXdss <- function(x, ...) {
  class(x) <- setdiff(class(x), "POSIXdss")
  NextMethod()
}
