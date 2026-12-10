HEC_DSS_SUPPORTED_VERSIONS <- ("7-JA-9")


#' Supported DSS Library Versions
#'
#' List supported DSS library versions.
#'
#' @return A vector of supported library versions.
#'
#' @export
dss_supported_versions <- function() {
  HEC_DSS_SUPPORTED_VERSIONS
}


#' Install HEC-DSS C Libraries
#'
#' Download the prebuilt HEC-DSS C library for the current platform.
#'
#' @param install_path The directory to extract the library into. By default,
#'   this is under the user's local application data directory on Windows,
#'   or `~/.dssrip2/hecdss` on Linux.
#' @param version The HEC-DSS library version to download. This dssrip2
#'   version supports `7-JA-9`.
#' @param overwrite If `FALSE`, fail if `install_path` already exists.
#' @return Invisibly, the directory containing the extracted library.
#'
#' @export
dss_install_libs <- function(
  install_path,
  version = dss_supported_versions(),
  overwrite = TRUE
) {
  if (
    !(requireNamespace("curl", quietly = TRUE) &&
      requireNamespace("jsonlite", quietly = TRUE) &&
      requireNamespace("digest", quietly = TRUE))
  ) {
    stop(
      "Packages 'curl', 'jsonlite', and 'digest' must be installed ",
      "in order to download HEC-DSS libraries."
    )
  }

  if (
    length(version) != 1L ||
      is.na(version) ||
      !grepl("^[[:alnum:].-]+$", version)
  ) {
    stop("'version' must be a single version string.")
  }
  if (!(version %in% HEC_DSS_SUPPORTED_VERSIONS)) {
    stop(
      "'version' is not supported by this dssrip2 version. Supported ",
      "HEC-DSS versions: ",
      paste(HEC_DSS_SUPPORTED_VERSIONS, collapse = ", "),
      "."
    )
  }

  platform <- dss_lib_platform()
  artifact_version <- paste(version, platform$classifier, sep = "-")

  if (missing(install_path)) {
    install_path <- dss_lib_default_dir()
  }
  install_path <- normalizePath(install_path, winslash = "/", mustWork = FALSE)
  if (dir.exists(install_path) && !isTRUE(overwrite)) {
    stop("Directory ", install_path, " already exists.")
  }

  assets <- asset_query_nexus(
    artifactId = "hecdss",
    repository = "maven-releases",
    group = "mil.army.usace.hec",
    version = artifact_version,
    maven.extension = "zip"
  )
  if (nrow(assets) != 1L) {
    stop(
      "Could not find exactly one HEC-DSS C library archive for ",
      artifact_version,
      "."
    )
  }

  if (
    !dir.exists(install_path) &&
      !dir.create(install_path, recursive = TRUE)
  ) {
    stop("Could not create directory ", install_path)
  }

  archive <- tempfile(fileext = ".zip")
  on.exit(unlink(archive), add = TRUE)
  curl_get(assets$downloadURL[1], path = archive)

  checksum <- digest::digest(archive, algo = "sha1", file = TRUE)
  if (!identical(tolower(checksum), tolower(assets$checksum.sha1[1]))) {
    stop("Error downloading HEC-DSS C library: SHA1 checksum mismatch.")
  }

  utils::unzip(archive, exdir = install_path)

  library_path <- file.path(install_path, platform$library)
  if (!file.exists(library_path)) {
    stop("The HEC-DSS archive did not contain ", platform$library, ".")
  }

  invisible(install_path)
}

#' Perform an HTTP GET Request
#'
#' Send an HTTP GET request, optionally adding query parameters or streaming
#' the response body to a file.
#'
#' @param url Request URL.
#' @param query Optional named list of query parameters.
#' @param path Optional file path for streaming the response body to disk.
#' @return A response returned by the `curl` package.
#' @keywords internal
curl_get <- function(url, query = NULL, path = NULL) {
  if (!is.null(query)) {
    query_string <- paste0(
      vapply(names(query), curl::curl_escape, character(1)),
      "=",
      vapply(
        query,
        function(x) curl::curl_escape(as.character(x)),
        character(1)
      ),
      collapse = "&"
    )
    separator <- if (grepl("?", url, fixed = TRUE)) "&" else "?"
    url <- paste0(url, separator, query_string)
  }

  response <- if (is.null(path)) {
    curl::curl_fetch_memory(url)
  } else {
    curl::curl_fetch_disk(url, path)
  }
  if (response$status_code >= 400L) {
    stop(
      "HTTP request failed with status ",
      response$status_code,
      ": ",
      url,
      call. = FALSE
    )
  }
  response
}

#' Query the HEC Nexus Asset Repository
#'
#' Find Maven assets matching the supplied coordinates and return their
#' download URLs and SHA1 checksums.
#'
#' @param artifactId Maven artifact identifier.
#' @param repository Nexus repository name.
#' @param group Maven group identifier.
#' @param version Artifact version.
#' @param maven.extension Maven asset extension.
#' @param maven.classifier Maven asset classifier.
#' @param url Nexus asset-search endpoint.
#' @return A data frame containing asset coordinates, download URLs, and
#'   checksums; an empty data frame if no assets match.
#' @keywords internal
asset_query_nexus <- function(
  artifactId,
  repository = "maven-releases",
  group = "",
  version = "",
  maven.extension = "jar",
  maven.classifier = "",
  url = "https://www.hec.usace.army.mil/nexus/service/rest/v1/search/assets"
) {
  query_params <- list(
    repository = repository,
    group = group,
    version = version,
    maven.artifactId = artifactId,
    maven.extension = maven.extension,
    maven.classifier = maven.classifier
  )

  response <- curl_get(url, query = query_params)
  contents <- jsonlite::fromJSON(
    rawToChar(response$content),
    simplifyVector = FALSE
  )
  assets <- contents$items
  continuation_token <- contents$continuationToken
  while (!is.null(continuation_token)) {
    response <- curl_get(
      url,
      query = c(query_params, list(continuationToken = continuation_token))
    )
    contents <- jsonlite::fromJSON(
      rawToChar(response$content),
      simplifyVector = FALSE
    )
    assets <- append(assets, contents$items)
    continuation_token <- contents$continuationToken
  }
  if (length(assets) == 0L) {
    return(data.frame(
      groupId = character(),
      artifactId = character(),
      version = character(),
      id = character(),
      path = character(),
      downloadURL = character(),
      checksum.sha1 = character(),
      stringsAsFactors = FALSE
    ))
  }

  extract <- function(item, key) {
    value <- item[[key]]
    if (is.null(value) || length(value) != 1L || is.na(value)) {
      stop("Nexus returned an asset without ", key, ".", call. = FALSE)
    }
    value
  }
  data.frame(
    groupId = vapply(assets, function(x) x$maven2$groupId, character(1)),
    artifactId = vapply(assets, function(x) x$maven2$artifactId, character(1)),
    version = vapply(assets, function(x) x$maven2$version, character(1)),
    id = vapply(assets, function(x) extract(x, "id"), character(1)),
    path = vapply(assets, function(x) extract(x, "path"), character(1)),
    downloadURL = vapply(
      assets,
      function(x) extract(x, "downloadUrl"),
      character(1)
    ),
    checksum.sha1 = vapply(
      assets,
      function(x) {
        checksum <- x$checksum$sha1
        if (is.null(checksum) || length(checksum) != 1L || is.na(checksum)) {
          stop(
            "Nexus returned an asset without a SHA1 checksum.",
            call. = FALSE
          )
        }
        checksum
      },
      character(1)
    ),
    stringsAsFactors = FALSE
  )
}

#' Get Native Library Platform Details
#'
#' Determine the supported HEC-DSS library archive classifier and filename
#' for the current operating system and architecture.
#'
#' @return A list with `classifier` and `library` elements.
#' @keywords internal
dss_lib_platform <- function() {
  os <- tolower(Sys.info()[["sysname"]])
  arch <- tolower(R.version$arch)
  if (os == "windows") {
    platform <- "win"
    library <- "hecdss.dll"
  } else if (os == "linux") {
    platform <- "linux"
    library <- "libhecdss.so"
  } else {
    stop(
      "Prebuilt HEC-DSS C libraries are currently supported ",
      "on Windows and Linux only."
    )
  }
  if (
    .Machine$sizeof.pointer != 8L ||
      !grepl("x86_64|amd64", arch)
  ) {
    stop(
      "Prebuilt HEC-DSS C libraries are currently available ",
      "for 64-bit x86_64 only."
    )
  }
  list(
    classifier = paste(platform, "x86_64", sep = "-"),
    library = library
  )
}

#' Get the Default Native Library Directory
#'
#' Return the user-level directory used by default for downloaded HEC-DSS
#' libraries.
#'
#' @return A directory path.
#' @keywords internal
dss_lib_default_dir <- function() {
  if (.Platform$OS.type == "windows") {
    user_dir <- Sys.getenv("LOCALAPPDATA")
    if (!nzchar(user_dir)) {
      user_dir <- path.expand("~")
    }
    normalizePath(
      file.path(user_dir, "dssrip2", "hecdss"),
      mustWork = FALSE
    )
  } else {
    file.path(path.expand("~"), ".dssrip2", "hecdss")
  }
}
