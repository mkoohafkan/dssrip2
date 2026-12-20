# dssrip2 (development version)

This release completely replaces the Java backend with bindings to the hecdss C library.

- **(Breaking Change)** `dss_install_monolith()` has been removed.
  Use `dss_install_libs()` to install the hecdss C library.
- **(Breaking Change)** Connections to DSSVue installations is no longer supported.
- **(Breaking change)** DSS version 6 files are no longer supported, as they are
  not supported by the hecdss C API.
- **(Breaking change)** New S3 Class `POSIXdss` mimics format of DSS timestamps
  (i.e., using 24:00 format for times). This may break code that relies on
  checking timestamps based on their printed format.
- **(Breaking change)** `dss_catalog()` and `dss_read()` now use the DSS API
  format for pattern matching of paths. Internal helpers allow the parsing of
  date ranges (e.g., "01Jan2010 - 15Jan2026") in path D parts to read only
  subsets of timeseries from a DSS file. This avoids needing to read an entire
  large timeseries before subsetting.
- Removed dependence on `package:lubridate`.
- Removed `package:terra`. Namespace required only when working with grid data.

# dssrip2 0.8-0

- Added Linux support (tested with Ubuntu 22.04).
- `dss_require()` is now silent (as it was always supposed to be).
- Fixed bug when writing `tibble` objects to DSS.

# dssrip2 0.7-1

- `dss_connect()` now issues a warning if the JVM has limited memory resources.

# dssrip2 0.7-0

- Revamped apporach to file handling. DSS files are now handled
  internally byt the package and users no longer need to explicitly
  open or close DSS files.
- New function `dss_convert()` to convert between DSS-6 and DSS-7 files.
