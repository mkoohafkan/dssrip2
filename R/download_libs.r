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
dss_install_libs = function(install_path, version = "7-JA-9",
  overwrite = TRUE) {
  if (!(requireNamespace("httr", quietly = TRUE) &&
        requireNamespace("digest", quietly = TRUE))) {
    stop("Packages 'httr' and 'digest' must be installed ",
      "in order to download HEC-DSS libraries.")
  }

  if (length(version) != 1L || is.na(version) ||
      !grepl("^[[:alnum:].-]+$", version)) {
    stop("'version' must be a single version string.")
  }
  if (!(version %in% HEC_DSS_SUPPORTED_VERSIONS)) {
    stop("'version' is not supported by this dssrip2 version. Supported ",
      "HEC-DSS versions: ",
      paste(HEC_DSS_SUPPORTED_VERSIONS, collapse = ", "), ".")
  }

  platform = dss_lib_platform()
  artifact_version = paste(version, platform$classifier, sep = "-")

  if (missing(install_path)) {
    install_path = dss_lib_default_dir()
  }
  install_path = normalizePath(install_path, winslash = "/", mustWork = FALSE)
  if (dir.exists(install_path) && !isTRUE(overwrite)) {
    stop("Directory ", install_path, " already exists.")
  }

  assets = asset_query_nexus(
    artifactId = "hecdss",
    repository = "maven-releases",
    group = "mil.army.usace.hec",
    version = artifact_version,
    maven.extension = "zip"
  )
  if (nrow(assets) != 1L) {
    stop("Could not find exactly one HEC-DSS C library archive for ",
      artifact_version, ".")
  }

  if (!dir.exists(install_path) &&
      !dir.create(install_path, recursive = TRUE)) {
    stop("Could not create directory ", install_path)
  }

  archive = tempfile(fileext = ".zip")
  on.exit(unlink(archive), add = TRUE)
  response = httr::GET(assets$downloadURL[1],
    httr::write_disk(archive, overwrite = TRUE))
  httr::stop_for_status(response)

  checksum = digest::digest(archive, algo = "sha1", file = TRUE)
  if (!identical(tolower(checksum),
      tolower(assets$checksum.sha1[1]))) {
    stop("Error downloading HEC-DSS C library: SHA1 checksum mismatch.")
  }

  utils::unzip(archive, exdir = install_path)

  library_path = file.path(install_path, platform$library)
  if (!file.exists(library_path)) {
    stop("The HEC-DSS archive did not contain ", platform$library, ".")
  }

  invisible(install_path)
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
asset_query_nexus = function(artifactId, repository = "maven-releases",
  group = "", version = "", maven.extension = "jar",
  maven.classifier = "",
  url = "https://www.hec.usace.army.mil/nexus/service/rest/v1/search/assets") {
  query_params = list(
    repository = repository,
    group = group,
    version = version,
    maven.artifactId = artifactId,
    maven.extension = maven.extension,
    maven.classifier = maven.classifier
  )

  response = httr::GET(url, query = query_params)
  httr::stop_for_status(response)
  contents = httr::content(response, as = "parsed")
  assets = contents$items
  continuation_token = contents$continuationToken
  while (!is.null(continuation_token)) {
    response = httr::GET(
      url,
      query = c(query_params, list(continuationToken = continuation_token))
    )
    httr::stop_for_status(response)
    contents = httr::content(response, as = "parsed")
    assets = append(assets, contents$items)
    continuation_token = contents$continuationToken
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

  extract = function(item, key) {
    value = item[[key]]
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
    downloadURL = vapply(assets, function(x) extract(x, "downloadUrl"),
      character(1)),
    checksum.sha1 = vapply(assets, function(x) {
      checksum = x$checksum$sha1
      if (is.null(checksum) || length(checksum) != 1L || is.na(checksum)) {
        stop("Nexus returned an asset without a SHA1 checksum.",
          call. = FALSE)
      }
      checksum
    }, character(1)),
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
dss_lib_platform = function() {
  os = tolower(Sys.info()[["sysname"]])
  arch = tolower(R.version$arch)
  if (os == "windows") {
    platform = "win"
    library = "hecdss.dll"
  } else if (os == "linux") {
    platform = "linux"
    library = "libhecdss.so"
  } else {
    stop("Prebuilt HEC-DSS C libraries are currently supported ",
      "on Windows and Linux only.")
  }
  if (.Machine$sizeof.pointer != 8L ||
      !grepl("x86_64|amd64", arch)) {
    stop("Prebuilt HEC-DSS C libraries are currently available ",
      "for 64-bit x86_64 only.")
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
dss_lib_default_dir = function() {
  if (tolower(Sys.info()[["sysname"]]) == "windows") {
    user_dir = Sys.getenv("LOCALAPPDATA")
    if (!nzchar(user_dir)) {
      user_dir = path.expand("~")
    }
  } else {
    user_dir = path.expand("~")
  }
  file.path(user_dir, "dssrip2", "hecdss")
}