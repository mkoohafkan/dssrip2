#' Get DSS Paths
#'
#' Get a list of DSS paths in a file.
#'
#' @inheritParams dss_squeeze
#' @param pattern A regular expression matched case-insensitively against the
#'   pathname catalog. Use `"*"` to return every path.
#' @param condensed If `TRUE`, combine paths that differ only in their D part.
#' @param rebuild Retained for compatibility. The native C API does not expose
#'   a catalog rebuild flag.
#' @return A character vector of paths.
#'
#' @seealso [dss_read()] [dss_parts_split()] [dss_parts_combine()]
#'   [dss_parts_replace()]
#' @export
dss_catalog <- function(
  filename,
  pattern = ".*",
  condensed = TRUE,
  rebuild = FALSE
) {
  if (!is.character(pattern) || length(pattern) != 1L || is.na(pattern)) {
    stop(
      "Argument 'pattern' must be a non-missing character scalar.",
      call. = FALSE
    )
  }
  if (!is.logical(condensed) || length(condensed) != 1L || is.na(condensed)) {
    stop("Argument 'condensed' must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.logical(rebuild) || length(rebuild) != 1L || is.na(rebuild)) {
    stop("Argument 'rebuild' must be TRUE or FALSE.", call. = FALSE)
  }
  if (rebuild) {
    warning(
      "'rebuild' is not supported by the native HEC-DSS catalog API.",
      call. = FALSE
    )
  }

  handle <- dss_file(filename)
  paths <- dss_file_catalog_cpp(
    handle,
    dss_lib_symbol("hec_dss_catalog"),
    dss_lib_symbol("hec_dss_record_count"),
    dss_lib_symbol("hec_dss_CONSTANT_MAX_PATH_SIZE")
  )
  if (condensed) {
    paths <- dss_condense_catalog(paths)
  }
  if (identical(pattern, "*")) {
    return(paths)
  }

  paths[grepl(pattern, paths, ignore.case = TRUE)]
}

#' Condense a DSS Catalog
#'
#' Combine catalog paths that match in every part except D, replacing D with
#' `"*"` when a group contains multiple records.
#'
#' @param paths Character vector of DSS pathnames.
#' @return A character vector with duplicate series condensed.
#' @keywords internal
dss_condense_catalog <- function(paths) {
  if (length(paths) < 2L) {
    return(paths)
  }
  parts <- dss_parts_split(paths)
  grouping_parts <- parts[DSS_PARTS[-4L]]
  groups <- do.call(
    interaction,
    c(grouping_parts, list(drop = TRUE, lex.order = TRUE))
  )
  group_ids <- as.integer(groups)
  first <- !duplicated(group_ids)
  condensed <- parts[first, , drop = FALSE]
  group_sizes <- tabulate(group_ids)
  condensed$D[group_sizes[group_ids[first]] > 1L] <- "*"
  dss_parts_combine(condensed)
}

#' DSS Path To Parts
#'
#' Split DSS paths into their six parts.
#'
#' @param path A vector of DSS paths.
#' @param keep If `TRUE`, preserve the supplied paths in the output.
#' @return A data frame with fields "A", "B", "C", "D", "E", and "F", and
#'   optional field "path" (if `keep = TRUE`).
#'
#' @seealso [dss_catalog()] [dss_parts_combine()] [dss_parts_replace()]
#' @export
dss_parts_split <- function(path, keep = FALSE) {
  assert_path_format(path)
  if (!is.logical(keep) || length(keep) != 1L || is.na(keep)) {
    stop("Argument 'keep' must be TRUE or FALSE.", call. = FALSE)
  }

  if (length(path) == 0L) {
    parts <- as.data.frame(
      matrix(character(), nrow = 0L, ncol = length(DSS_PARTS)),
      stringsAsFactors = FALSE
    )
  } else {
    parts <- lapply(strsplit(path, "/", fixed = TRUE), function(x) x[2:7])
    parts <- as.data.frame(do.call(rbind, parts), stringsAsFactors = FALSE)
  }
  names(parts) <- DSS_PARTS
  if (keep) {
    data.frame(
      path = path,
      parts,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  } else {
    parts[DSS_PARTS]
  }
}


#' DSS Parts To Path
#'
#' Combine DSS path parts into paths.
#'
#' @param parts A data frame containing DSS path part columns "A", "B", "C",
#'   "D", "E", and "F".
#' @return A character vector of paths.
#'
#' @seealso [dss_catalog()] [dss_parts_split()] [dss_parts_replace()]
#' @export
dss_parts_combine <- function(parts) {
  assert_parts_format(parts)
  part_values <- lapply(parts[DSS_PARTS], as.character)
  invalid <- vapply(
    part_values,
    function(x) {
      anyNA(x) || any(grepl("/", x, fixed = TRUE))
    },
    logical(1)
  )
  if (any(invalid)) {
    stop("Path parts must not contain missing values or '/'.", call. = FALSE)
  }
  paste0("/", do.call(paste, c(part_values, sep = "/")), "/")
}


#' Replace DSS Path Parts
#'
#' Replace DSS path parts with specified values.
#'
#' @inheritParams dss_parts_split
#' @param replacement A named list of replacement path parts "A", "B", "C",
#'   "D", "E", and "F".
#' @return A vector of paths, with the specified parts replaced.
#'
#' @seealso [dss_catalog()] [dss_parts_split()] [dss_parts_combine()]
#' @export
dss_parts_replace <- function(path, replacement = list()) {
  assert_path_format(path)
  if (!is.list(replacement)) {
    stop("Argument 'replacement' must be a named list.", call. = FALSE)
  }
  bad <- setdiff(names(replacement), DSS_PARTS)
  if (length(bad) > 0L) {
    stop(
      "Unrecognized path parts: ",
      paste(bad, collapse = ", "),
      call. = FALSE
    )
  }
  parts <- dss_parts_split(path)
  for (part in names(replacement)) {
    parts[part] <- replacement[part]
  }
  dss_parts_combine(parts)
}

#' Assert DSS Path Format
#'
#' Verify that every value is a non-missing character pathname containing
#' exactly six slash-delimited DSS parts.
#'
#' @param path Character vector of DSS pathnames.
#' @return `path`, invisibly.
#' @keywords internal
assert_path_format <- function(path) {
  if (
    !is.character(path) ||
      anyNA(path) ||
      any(!grepl("^/[^/]*/[^/]*/[^/]*/[^/]*/[^/]*/[^/]*/$", path))
  ) {
    stop("Unexpected path formats.", call. = FALSE)
  }
  invisible(path)
}

#' Assert DSS Path-Parts Format
#'
#' Verify that an object is a data frame containing all six DSS part columns.
#'
#' @param parts Object expected to be a DSS path-parts data frame.
#' @return `parts`, invisibly.
#' @keywords internal
assert_parts_format <- function(parts) {
  if (!is.data.frame(parts)) {
    stop("'parts' must be a data frame.", call. = FALSE)
  }
  missing <- setdiff(DSS_PARTS, names(parts))
  if (length(missing) > 0L) {
    stop("Missing path parts: ", paste(missing, collapse = ", "), call. = FALSE)
  }
  invisible(parts)
}
