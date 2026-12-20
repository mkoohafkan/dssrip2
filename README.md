# DSS R Interface Project (2)

<!-- badges: start -->
[![CRAN_Status_Badge](https://www.r-pkg.org/badges/version/dssrip2)](https://cran.r-project.org/package=dssrip2)
[![Project Status: Active](https://www.repostatus.org/badges/latest/active.svg)](https://www.repostatus.org/#active)
[![R-CMD-check](https://github.com/mkoohafkan/dssrip2/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/mkoohafkan/dssrip2/actions/workflows/R-CMD-check.yaml)
[![Codecov test coverage](https://raw.githubusercontent.com/mkoohafkan/dssrip2/refs/heads/gh-test-coverage/coverage.svg)](https://raw.githubusercontent.com/mkoohafkan/dssrip2/refs/heads/gh-test-coverage/coverage.md)
<!-- badges: end -->

`dssrip2` is an R interface to the native
[HEC-DSS C API](https://www.hec.usace.army.mil/confluence/dssdocs/dsscprogrammer)
(source code available [on GitHub](https://github.com/HydrologicEngineeringCenter/hec-dss/)).

It supports
reading time series, paired data, and grids, and writing time series and
paired data.

The package supports DSS 7 files and provides prebuilt HEC-DSS libraries
for 64-bit x86-64 Windows and Linux. DSS 6 files must be converted to DSS 7
with HEC-DSSVue before use. Grid writing is not implemented.

## Installation

Install the R package from GitHub:

```r
remotes::install_github("mkoohafkan/dssrip2")
```

The HEC-DSS native library is installed separately from the R package.
Install `curl`, `jsonlite`, and `digest` to use the library downloader, then
download the supported library for your platform and load it into the R session:

```r
install.packages(c("curl", "jsonlite", "digest"))
library(dssrip2)

dss_install_libs()
dss_connect()
dss_api_version()
```

By default, the library is installed under the user's local application
data directory on Windows or `~/.dssrip2/hecdss` on Linux. For a custom
location, pass the directory to both functions:

```r
library_dir <- file.path(path.expand("~"), "hecdss")
dss_install_libs(install_path = library_dir)
dss_connect(dss_home = library_dir)
```

To reuse a custom location in later sessions, set `dss.lib` in `.Rprofile`:

```r
options(dss.lib = file.path(path.expand("~"), "hecdss"))
```

Then call `dss_connect()` after loading `dssrip2` in each R session. To
connect automatically when attaching the package, set `dss.autoconnect` in
`.Rprofile`:

```r
options(dss.autoconnect = TRUE)
```

Automatic connection checks the configured `dss.lib` directory, or the
default installation directory if `dss.lib` is unset. If the library is not
there, `dssrip2` still attaches and prints a startup message; it does not
download the library automatically. The native library remains loaded until
R exits; restart R to switch libraries. This package uses the native C API
and does not require Java or HEC-DSSVue to be installed.

### Message verbosity

HEC-DSS messages are set globally for the loaded library. By default,
`dss_connect()` applies message level 2 (terse output). Set the
`dss.messagelevel` option before connecting to use a different startup
level:

```r
options(dss.messagelevel = 1L)
dss_connect()
```

You can also change the level directly at any time with
`dss_message_level()`; it persists across subsequent DSS calls. Values 2-3
produce terse output, 4 is general/default output, 5-10 enable user
diagnostics, and 11-15 enable internal diagnostics. Level 0 requests that
all messages, including errors, be suppressed; HEC-DSS notes that this is
not guaranteed and discourages it.

## Reading data

`dss_catalog()` lists records in a DSS file. Its `pattern` argument is a
case-insensitive regular expression, and the default `condensed = TRUE`
combines paths that differ only in their D part:

```r
exfile <- system.file("extdata/example.dss", package = "dssrip2")
dss_catalog(exfile)
dss_catalog(exfile, pattern = "FLOW")
```

`dss_read()` determines the record type from the file. It returns data
frames for regular and irregular time series or paired data, and a
`terra::SpatRaster` for grid data. For time series, the default
`full = TRUE` reads across D-part blocks; use `full = FALSE` to read only
the block named by the D part:

```r
# Read the full daily flow series
flow_path <- "/BRANDYWINE CREEK/WILMINGTON, DE/FLOW//1DAY/USGS/"
flow <- dss_read(exfile, flow_path)

# Read only the block named by this D part
flow_block <- dss_read(
  exfile,
  "/BRANDYWINE CREEK/WILMINGTON, DE/FLOW/01JAN1948/1DAY/USGS/",
  full = FALSE
)

# Read paired data
rating_path <- paste0(
  "/BRANDYWINE CREEK/WILMINGTON, DE/",
  "FLOW-STAGE///GENERATED DATA PAIRS/"
)
rating <- dss_read(exfile, rating_path)
```

Path utilities `dss_parts_split()`, `dss_parts_replace()`, and
`dss_parts_combine()` help inspect and modify DSS pathnames. Read metadata
is available with `dss_attributes()`.

## Writing data

Create a new DSS 7 file with `dss_create()`. `dss_write()` infers the
container from the input: a data frame with a `POSIXct` first column is a
time series; a numeric data frame is paired data. Use `dss_add_attributes()`
to attach the metadata required for each record type.

For regular time series, timestamps must match the interval in the E part.
Use an `IR-*` interval in the E part for irregular time series.

```r
outfile <- tempfile(fileext = ".dss")
dss_create(outfile)

daily_flow <- data.frame(
  datetime = seq(
    as.POSIXct("2021-01-01", tz = "Etc/GMT+0"),
    as.POSIXct("2021-01-03", tz = "Etc/GMT+0"),
    by = "1 day"
  ),
  flow = c(100, 120, 110)
)
daily_flow <- dss_add_attributes(
  daily_flow,
  list(type = "PER-AVER", units = "cfs")
)
dss_write(daily_flow, outfile, "/EXAMPLE/LOCATION/FLOW//1DAY/R DATA/")

rating_curve <- data.frame(flow = c(100, 250, 500), stage = c(2.1, 2.8, 3.6))
rating_curve <- dss_add_attributes(
  rating_curve,
  list(xtype = "UNT", ytype = "UNT", xunits = "cfs", yunits = "feet")
)
dss_write(
  rating_curve, outfile,
  "/EXAMPLE/LOCATION/FLOW-STAGE///RATING CURVE/"
)
```

Time series require `type` and `units`. Paired data require `xtype`,
`ytype`, `xunits`, and `yunits`. See `?dss_add_attributes` for details.

## Closing files

File handles are cached for reuse and closed automatically when the package
is detached. Close a file explicitly when finished, or close all cached
handles with `dss_close_all()`:

```r
dss_close(outfile)
# or: dss_close_all()
```

See the [Quick Start vignette](vignettes/quickstart.rmd) and the function
help pages for more examples and details.
