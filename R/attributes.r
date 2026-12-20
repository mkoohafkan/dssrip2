#' DSS Attributes
#'
#' Get and set metadata used when writing DSS records.
#'
#' @param x An R object to read or modify.
#' @return `dss_attributes()` returns the object's `dss_attributes` list.
#'   `dss_add_attributes()` returns `x` with the supplied metadata added.
#'
#' @export
dss_attributes <- function(x) {
  attr(x, "dss_attributes", exact = TRUE)
}


#' @rdname dss_attributes
#'
#' @param attributes_list A named list of DSS metadata to add or replace.
#'   Time series require `type` and `units`. Paired data require `xtype`,
#'   `ytype`, `xunits`, and `yunits`.
#' @export
dss_add_attributes <- function(x, attributes_list = list()) {
  if (!dss_is_named_list(attributes_list)) {
    stop("'attributes_list' must be a named list.", call. = FALSE)
  }
  existing <- dss_attributes(x)
  if (is.null(existing)) {
    existing <- list()
  } else if (!dss_is_named_list(existing)) {
    stop("'x' must have a named 'dss_attributes' list.", call. = FALSE)
  }

  for (i in seq_along(attributes_list)) {
    existing[[names(attributes_list)[[i]]]] <- attributes_list[[i]]
  }
  requirements <- dss_attribute_requirements(x)
  dss_validate_attributes(
    existing,
    requirements$required,
    requirements$optional
  )
  attr(x, "dss_attributes") <- existing
  x
}

#' Get Metadata Requirements for a Data Container
#'
#' Return the required and optional `dss_attributes` fields for the
#' container inferred from an R object.
#'
#' @param x Data frame or grid object to inspect.
#' @return A list with character vectors named `required` and `optional`.
#' @keywords internal
dss_attribute_requirements <- function(x) {
  container <- dss_guess_container(x)
  switch(
    container,
    timeseries = list(
      required = c("type", "units"),
      optional = character()
    ),
    paired = list(
      required = c("xtype", "ytype", "xunits", "yunits"),
      optional = c("xparameter", "yparameter")
    ),
    grid = list(required = character(), optional = character()),
    stop("Unsupported DSS data container.", call. = FALSE)
  )
}

#' Validate DSS Metadata
#'
#' Check that a metadata list contains all required fields, no unrecognized
#' fields, and non-empty character values for required fields.
#'
#' @param attributes Named metadata list.
#' @param required Names that must be present.
#' @param optional Additional permitted names.
#' @return The validated `attributes` list.
#' @keywords internal
dss_validate_attributes <- function(
  attributes,
  required,
  optional = character()
) {
  if (!dss_is_named_list(attributes)) {
    stop("'x' must have a named 'dss_attributes' list.", call. = FALSE)
  }
  missing <- setdiff(required, names(attributes))
  if (length(missing) > 0L) {
    stop(
      "Missing required attributes: ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }
  unrecognized <- setdiff(names(attributes), c(required, optional))
  if (length(unrecognized) > 0L) {
    stop(
      "Unrecognized attributes: ",
      paste(unrecognized, collapse = ", "),
      call. = FALSE
    )
  }
  for (name in required) {
    value <- attributes[[name]]
    if (
      !is.character(value) ||
        length(value) != 1L ||
        is.na(value) ||
        !nzchar(value)
    ) {
      stop(
        "DSS attribute '",
        name,
        "' must be a non-empty character scalar.",
        call. = FALSE
      )
    }
  }
  attributes
}

#' Check for a Named List
#'
#' Test whether an object is a list whose elements all have non-empty,
#' non-missing names. An empty list is considered valid.
#'
#' @param x Object to test.
#' @return A single logical value.
#' @keywords internal
dss_is_named_list <- function(x) {
  is.list(x) &&
    (length(x) == 0L ||
      (!is.null(names(x)) && !anyNA(names(x)) && all(nzchar(names(x)))))
}
