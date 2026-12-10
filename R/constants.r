DSS_DATA_TYPES <- c(
  "Regular-interval time series" = 100L,
  "Regular-interval time series pattern" = 101L,
  "Regular-interval time series doubles" = 105L,
  "Irregular-interval time series" = 110L,
  "Irregular-interval time series pattern" = 111L,
  "Irregular-interval time series doubles" = 115L,
  "Paired Data" = 200L,
  "Paired Data doubles" = 205L,
  "Text Data" = 300L,
  "Gridded - Undefined grid with time" = 400L,
  "Gridded - Undefined grid" = 401L,
  "Gridded - HRAP grid with time reference" = 410L,
  "Gridded - HRAP grid" = 411L,
  "Gridded - Albers with time reference" = 420L,
  "Gridded - Albers" = 421L,
  "Gridded - SHG with time reference" = 430L,
  "Gridded - SHG" = 431L
)


TSC_TYPES <- c("INST-VAL", "INST-CUM", "PER-AVER", "PER-CUM")

TSC_INTERVALS <- c(
  "1MIN",
  "2MIN",
  "3MIN",
  "4MIN",
  "5MIN",
  "6MIN",
  "10MIN",
  "12MIN",
  "15MIN",
  "20MIN",
  "30MIN",
  "1HOUR",
  "2HOUR",
  "3HOUR",
  "4HOUR",
  "6HOUR",
  "8HOUR",
  "12HOUR",
  "1DAY",
  "1WEEK",
  "1MON",
  "SEMI-MONTH",
  "TRI-MONTH",
  "1YEAR",
  "IR-DAY",
  "IR-MON",
  "IR-YEAR",
  "IR-DECADE",
  "IR-CENTURY"
)

DSS_MISSING_VALUE <- -3.402823466385288603362e+38
DSS_C_API_MISSING_VALUE <- -901
DSS_PARTS <- LETTERS[1:6]

DSS_ORIGIN <- "1899-12-31 00:00:00"
DSS_TIMEZONE <- "Etc/GMT+0"
DSS_JULIAN_ORIGIN <- as.POSIXct(
  DSS_ORIGIN,
  format = "%Y-%m-%d %H:%M:%S",
  tz = DSS_TIMEZONE
)

# Native time arrays count these units from julianBaseDate, measured in days
# from DSS_JULIAN_ORIGIN.
DSS_TIME_GRANULARITY_SECONDS <- c(
  second = 1L,
  minute = 60L,
  hour = 3600L,
  day = 86400L
)

HEC_DSS_BUFFER_TOO_SMALL <- -17L
HEC_DSS_MAX_CNOTE_LENGTH <- 4096L

DSS_STORE_FLAG_REGULAR <- c(
  replace = 0L,
  fill_missing = 1L,
  write_missing = 2L,
  delete_if_all_missing = 3L,
  keep_valid = 4L
)

DSS_STORE_FLAG_IRREGULAR <- c(
  merge = 0L,
  replace = 1L
)
