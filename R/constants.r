TSC_TYPES = c("INST-VAL", "INST-CUM", "PER-AVER", "PER-CUM")

TSC_INTERVALS = c(
  "1MIN", "2MIN", "3MIN", "4MIN", "5MIN", "6MIN",
  "10MIN", "12MIN", "15MIN", "20MIN", "30MIN", "1HOUR", "2HOUR",
  "3HOUR", "4HOUR", "6HOUR", "8HOUR", "12HOUR", "1DAY", "1WEEK",
  "1MON", "SEMI-MONTH", "TRI-MONTH", "1YEAR", "IR-DAY", "IR-MON",
  "IR-YEAR", "IR-DECADE", "IR-CENTURY"
)

DSS_MISSING_VALUE = -3.402823466385288603362e+38
DSS_C_API_MISSING_VALUE = -901
DSS_PARTS = LETTERS[1:6]

DSS_ORIGIN = "1899-12-31 00:00:00"
DSS_TIMEZONE = "Etc/GMT+0"
DSS_JULIAN_ORIGIN = as.POSIXct(
  DSS_ORIGIN,
  format = "%Y-%m-%d %H:%M:%S",
  tz = DSS_TIMEZONE
)

# Native time arrays count these units from julianBaseDate, measured in days
# from DSS_JULIAN_ORIGIN.
DSS_TIME_GRANULARITY_SECONDS = c(
  second = 1L,
  minute = 60L,
  hour = 3600L,
  day = 86400L
)

HEC_DSS_BUFFER_TOO_SMALL = -17L
HEC_DSS_MAX_CNOTE_LENGTH = 4096L
HEC_DSS_SUPPORTED_VERSIONS = "7-JA-9"

DSS_STORE_FLAG_REGULAR = c(
  replace = 0L,
  fill_missing = 1L,
  write_missing = 2L,
  delete_if_all_missing = 3L,
  keep_valid = 4L
)

DSS_STORE_FLAG_IRREGULAR = c(
  merge = 0L,
  replace = 1L
)