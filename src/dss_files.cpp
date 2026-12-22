#include <cpp11.hpp>
#include <algorithm>
#include <climits>
#include <memory>
#include <string>
#include <vector>

struct dss_file;

using dss_api_version_fn = const char *(*)();
using dss_set_value_fn = int (*)(const char *, int);
using dss_open_fn = int (*)(const char *, dss_file **);
using dss_close_fn = int (*)(dss_file *);
using dss_get_version_fn = int (*)(dss_file *);
using dss_get_file_version_fn = int (*)(const char *);
using dss_squeeze_fn = int (*)(const char *);
using dss_record_count_fn = int (*)(dss_file *);
using dss_catalog_fn =
    int (*)(dss_file *, char *, int *, const char *, int, int);
using dss_max_path_size_fn = int (*)();
using dss_data_type_fn = int (*)(dss_file *, const char *);
using dss_delete_fn = int (*)(dss_file *, const char *);
using dss_ts_store_regular_fn =
    int (*)(dss_file *, const char *, const char *, const char *, double *,
            int, int *, int, const char *, int, int, const char *, const char *,
            const char *, int);
using dss_ts_store_irregular_fn =
    int (*)(dss_file *, const char *, const char *, int *, int, double *, int,
            int *, int, const char *, int, int, const char *, const char *,
            const char *, int);
using dss_pd_store_fn =
    int (*)(dss_file *, const char *, double *, int, double *, int, int, int,
            const char *, const char *, const char *, const char *, const char *,
            int, const char *);
using dss_ts_sizes_fn =
    int (*)(dss_file *, const char *, const char *, const char *, const char *,
            const char *, int *, int *);
using dss_ts_range_fn =
    int (*)(dss_file *, const char *, int, int *, int *, int *, int *);
using dss_date_to_ymd_fn =
    int (*)(const char *date, int *year, int *month, int *day);
using dss_date_to_julian_fn = int(*)(const char *date);
using dss_ts_retrieve_fn =
    int (*)(dss_file *, const char *, const char *, const char *, const char *,
            const char *, int *, double *, int, char *, int, int *, int *, int,
            int *, int *, char *, int, char *, int, char *, int);
using dss_pd_retrieve_info_fn =
    int (*)(dss_file *, const char *, int *, int *, char *, int, char *, int,
            char *, int, char *, int, int *);
using dss_pd_retrieve_fn =
    int (*)(dss_file *, const char *, double *, int, double *, int, int *, int *,
            char *, int, char *, int, char *, int, char *, int, char *, int,
            char *, int);
using dss_grid_retrieve_fn =
    int (*)(dss_file *, const char *, int, int *, int *, int *, int *, int *,
            int *, int *, int *, int *, int *, int *, char *, int, char *, int,
            char *, int, char *, int, char *, int, float *, float *, float *,
            float *, float *, float *, float *, float *, int, int *, float *,
            int);

struct dss_file_handle {
  dss_file_handle(dss_file *file, dss_close_fn close_fn)
      : file(file), close_fn(close_fn) {}

  ~dss_file_handle() {
    if (file != nullptr) {
      close_fn(file);
    }
  }

  int close() {
    dss_file *closing_file = file;
    file = nullptr;
    return close_fn(closing_file);
  }

  dss_file *file;
  dss_close_fn close_fn;
};

static dss_file_handle *dss_get_handle(cpp11::sexp handle_sexp) {
  if (TYPEOF(handle_sexp.data()) != EXTPTRSXP) {
    cpp11::stop("Invalid DSS file handle.");
  }
  cpp11::external_pointer<dss_file_handle> handle(handle_sexp.data());
  dss_file_handle *file = handle.get();
  if (file == nullptr || file->file == nullptr) {
    cpp11::stop("DSS file handle is closed or invalid.");
  }
  return file;
}

static void *dss_symbol_address(cpp11::sexp symbol, const char *name) {
  if (TYPEOF(symbol.data()) != EXTPTRSXP) {
    cpp11::stop("Invalid native symbol address for %s.", name);
  }
  void *address = R_ExternalPtrAddr(symbol.data());
  if (address == nullptr) {
    cpp11::stop("Invalid native symbol address for %s.", name);
  }
  return address;
}

template <typename Fn>
inline Fn dss_symbol(
    cpp11::sexp symbol,
    const char* name)
{
  return reinterpret_cast<Fn>(
      dss_symbol_address(symbol, name));
}

[[cpp11::register]]
cpp11::writable::strings dss_file_api_version_cpp(
    cpp11::sexp version_symbol) {
  dss_api_version_fn version_fn =
    dss_symbol<dss_api_version_fn>(
        version_symbol, "hec_dss_api_version");
  const char *version = version_fn();
  if (version == nullptr) {
    cpp11::stop("HEC-DSS returned a null C API version.");
  }

  cpp11::writable::strings result(1);
  result[0] = version;
  return result;
}

[[cpp11::register]]
int dss_file_set_message_level_cpp(int message_level,
                                   cpp11::sexp set_value_symbol) {
  dss_set_value_fn set_value_fn =
      dss_symbol<dss_set_value_fn>(
          set_value_symbol, "hec_dss_set_value");
  return set_value_fn("mlvl", message_level);
}

static const char *dss_filename(cpp11::strings filename) {
  if (filename.size() != 1 || filename[0] == NA_STRING) {
    cpp11::stop("'filename' must be a non-missing character scalar.");
  }
  return Rf_translateChar(STRING_ELT(filename.data(), 0));
}

static const char *dss_pathname(cpp11::strings pathname) {
  if (pathname.size() != 1 || pathname[0] == NA_STRING) {
    cpp11::stop("'path' must be a non-missing character scalar.");
  }
  return Rf_translateChar(STRING_ELT(pathname.data(), 0));
}

static const char *dss_optional_string(cpp11::strings value,
                                      const char *argument) {
  if (value.size() != 1 || value[0] == NA_STRING) {
    cpp11::stop("'%s' must be a non-missing character scalar.", argument);
  }
  const char *string = Rf_translateChar(STRING_ELT(value.data(), 0));
  return string[0] == '\0' ? nullptr : string;
}

static const char *dss_required_string(cpp11::strings value,
                                       const char *argument) {
  const char *string = dss_optional_string(value, argument);
  if (string == nullptr) {
    cpp11::stop("'%s' must not be empty.", argument);
  }
  return string;
}

static std::vector<double> dss_copy_values(cpp11::doubles values,
                                           const char *argument) {
  if (values.size() == 0 || values.size() > INT_MAX) {
    cpp11::stop("'%s' must contain between 1 and INT_MAX values.", argument);
  }
  std::vector<double> result(static_cast<size_t>(values.size()));
  for (R_xlen_t i = 0; i < values.size(); i++) {
    result[static_cast<size_t>(i)] = values[i];
  }
  return result;
}

static std::vector<int> dss_copy_integers(cpp11::integers values,
                                          const char *argument,
                                          bool allow_empty) {
  if ((!allow_empty && values.size() == 0) || values.size() > INT_MAX) {
    cpp11::stop("'%s' has an invalid length.", argument);
  }
  std::vector<int> result(static_cast<size_t>(values.size()));
  for (R_xlen_t i = 0; i < values.size(); i++) {
    if (values[i] == NA_INTEGER) {
      cpp11::stop("'%s' must not contain missing values.", argument);
    }
    result[static_cast<size_t>(i)] = values[i];
  }
  return result;
}

[[cpp11::register]]
cpp11::sexp dss_file_open_cpp(cpp11::strings filename,
                              cpp11::sexp open_symbol,
                              cpp11::sexp close_symbol) {
  dss_open_fn open_fn =
      dss_symbol<dss_open_fn>(
          open_symbol, "hec_dss_open");
  dss_close_fn close_fn =
      dss_symbol<dss_close_fn>(
          close_symbol, "hec_dss_close");

  std::unique_ptr<dss_file_handle> handle(
      new dss_file_handle(nullptr, close_fn));
  dss_file *file = nullptr;
  int status = open_fn(dss_filename(filename), &file);
  if (status != 0 || file == nullptr) {
    cpp11::stop("Could not open DSS file (HEC-DSS status %d).", status);
  }

  handle->file = file;
  cpp11::external_pointer<dss_file_handle> external_handle(handle.get());
  handle.release();
  return cpp11::sexp(static_cast<SEXP>(external_handle));
}

[[cpp11::register]]
int dss_file_close_cpp(cpp11::sexp handle_sexp) {
  return dss_get_handle(handle_sexp)->close();
}

[[cpp11::register]]
int dss_get_version_cpp(
    cpp11::sexp handle_sexp,
    cpp11::sexp version_symbol)
{
  dss_get_version_fn version_fn =
      dss_symbol<dss_get_version_fn>(
              version_symbol, "hec_dss_getVersion");

  return version_fn(
      dss_get_handle(handle_sexp)->file);
}


[[cpp11::register]]
int dss_get_file_version_cpp(
    cpp11::strings filename,
    cpp11::sexp file_version_symbol)
{
  dss_get_file_version_fn get_file_version_fn =
      dss_symbol<dss_get_file_version_fn>(
              file_version_symbol, "hec_dss_getFileVersion");

  return get_file_version_fn(
      dss_filename(filename));
}


[[cpp11::register]]
cpp11::writable::strings dss_file_catalog_cpp(
    cpp11::sexp handle_sexp, cpp11::sexp catalog_symbol,
    cpp11::strings path_filter,
    cpp11::sexp record_count_symbol, cpp11::sexp max_path_size_symbol) {
  dss_catalog_fn catalog_fn =
      dss_symbol<dss_catalog_fn>(
          catalog_symbol, "hec_dss_catalog");
  dss_record_count_fn record_count_fn =
      dss_symbol<dss_record_count_fn>(
          record_count_symbol, "hec_dss_record_count");
  dss_max_path_size_fn max_path_size_fn =
      dss_symbol<dss_max_path_size_fn>(
          max_path_size_symbol, "hec_dss_CONSTANT_MAX_PATH_SIZE");

  dss_file_handle *handle = dss_get_handle(handle_sexp);
  int count = record_count_fn(handle->file);
  if (count < 0) {
    cpp11::stop("Could not retrieve DSS record count (status %d).", count);
  }
  if (count == 0) {
    return cpp11::writable::strings(static_cast<R_xlen_t>(0));
  }
  const char *path = dss_pathname(path_filter);
  int path_size = max_path_size_fn();
  if (path_size <= 0) {
    cpp11::stop("Invalid maximum DSS pathname size: %d.", path_size);
  }

  std::vector<char> path_buffer(
      static_cast<size_t>(count) * static_cast<size_t>(path_size), '\0');
  std::vector<int> record_types(static_cast<size_t>(count));
  int path_count = catalog_fn(handle->file, path_buffer.data(),
                              record_types.data(), path, count, path_size);
  if (path_count < 0) {
    cpp11::stop("Could not retrieve DSS catalog (status %d).", path_count);
  }
  if (path_count > count) {
    cpp11::stop("DSS catalog returned more paths than the available buffer.");
  }

  cpp11::writable::strings paths(path_count);
  for (int i = 0; i < path_count; i++) {
    const char *path = path_buffer.data() +
        static_cast<size_t>(i) * static_cast<size_t>(path_size);
    const char *end = std::find(path, path + path_size, '\0');
    if (end == path + path_size) {
      cpp11::stop("DSS pathname exceeds the maximum supported size.");
    }
    paths[i] = std::string(path, end);
  }
  return paths;
}

[[cpp11::register]]
int dss_file_data_type_cpp(cpp11::sexp handle_sexp,
                           cpp11::strings pathname,
                           cpp11::sexp data_type_symbol) {
  dss_data_type_fn data_type_fn =
      dss_symbol<dss_data_type_fn>(
          data_type_symbol, "hec_dss_dataType");
  return data_type_fn(dss_get_handle(handle_sexp)->file,
                      dss_pathname(pathname));
}

[[cpp11::register]]
cpp11::writable::list dss_file_ts_range_cpp(
    cpp11::sexp handle_sexp, cpp11::strings pathname, int full_set,
    cpp11::sexp range_symbol) {
  dss_ts_range_fn range_fn =
      dss_symbol<dss_ts_range_fn>(
          range_symbol, "hec_dss_tsGetDateTimeRange");
  int first_julian = 0;
  int first_seconds = 0;
  int last_julian = 0;
  int last_seconds = 0;
  int status = range_fn(dss_get_handle(handle_sexp)->file,
                        dss_pathname(pathname), full_set, &first_julian,
                        &first_seconds, &last_julian, &last_seconds);
  if (status != 0) {
    cpp11::stop("Could not retrieve time-series date range "
                "(HEC-DSS status %d).",
                status);
  }

  cpp11::writable::integers first_date(1);
  cpp11::writable::integers first_time(1);
  cpp11::writable::integers last_date(1);
  cpp11::writable::integers last_time(1);
  first_date[0] = first_julian;
  first_time[0] = first_seconds;
  last_date[0] = last_julian;
  last_time[0] = last_seconds;
  cpp11::writable::list result(4);
  result[0] = cpp11::as_sexp(first_date);
  result[1] = cpp11::as_sexp(first_time);
  result[2] = cpp11::as_sexp(last_date);
  result[3] = cpp11::as_sexp(last_time);
  result.names() = {"first_julian", "first_seconds", "last_julian",
                    "last_seconds"};
  return result;
}


cpp11::writable::list dss_date_to_ymd_cpp(
cpp11::strings date_arg, cpp11::sexp date_symbol) {

    dss_date_to_ymd_fn date_convert_fn =
        dss_symbol<dss_date_to_ymd_fn>(
            date_symbol, "hec_dss_dateToYearMonthDay");
  int year = 0;
  int month = 0;
  int day = 0;
  const char *date = dss_required_string(date_arg, "date");
  int status = date_convert_fn(date, &year,
                               &month, &day);
    if (status != 0) {
        cpp11::stop("Could not parse date "
                "(HEC-DSS status %d).",
                status);
    }
  cpp11::writable::integers out_year(1);
  cpp11::writable::integers out_month(1);
  cpp11::writable::integers out_day(1);
  out_year[0] = year;
  out_month[0] = month;
  out_day[0] = day;
  cpp11::writable::list result(3);
  result[0] = cpp11::as_sexp(out_year);
  result[1] = cpp11::as_sexp(out_month);
  result[2] = cpp11::as_sexp(out_day);
  result.names() = {"year", "month", "day"};
  return result;

}


[[cpp11::register]]
int dss_date_to_julian_cpp(
cpp11::strings date_arg, cpp11::sexp date_symbol) {

    const char *date = dss_required_string(date_arg, "date");
    dss_date_to_julian_fn date_convert_fn =
        dss_symbol<dss_date_to_julian_fn>(
            date_symbol, "hec_dss_dateToJulian");
    return date_convert_fn(date);
}


[[cpp11::register]]
cpp11::writable::list dss_file_ts_retrieve_cpp(
    cpp11::sexp handle_sexp, cpp11::strings pathname,
    cpp11::strings start_date_arg, cpp11::strings start_time_arg,
    cpp11::strings end_date_arg, cpp11::strings end_time_arg,
    int requested_array_size, cpp11::sexp sizes_symbol,
    cpp11::sexp retrieve_symbol) {
  dss_ts_sizes_fn sizes_fn =
      dss_symbol<dss_ts_sizes_fn>(
          sizes_symbol, "hec_dss_tsGetSizes");
  dss_ts_retrieve_fn retrieve_fn =
      dss_symbol<dss_ts_retrieve_fn>(
          retrieve_symbol, "hec_dss_tsRetrieve");
  dss_file *file = dss_get_handle(handle_sexp)->file;
  const char *path = dss_pathname(pathname);
  const char *start_date = dss_optional_string(start_date_arg, "startDate");
  const char *start_time_value =
      dss_optional_string(start_time_arg, "startTime");
  const char *end_date_value = dss_optional_string(end_date_arg, "endDate");
  const char *end_time_value = dss_optional_string(end_time_arg, "endTime");

  int number_values = 0;
  int quality_width = 0;
  const char *size_start_date = start_date == nullptr ? "" : start_date;
  const char *size_start_time =
      start_time_value == nullptr ? "" : start_time_value;
  const char *size_end_date = end_date_value == nullptr ? "" : end_date_value;
  const char *size_end_time =
      end_time_value == nullptr ? "" : end_time_value;
  int status = sizes_fn(file, path, size_start_date, size_start_time,
                        size_end_date, size_end_time, &number_values,
                        &quality_width);
  if (status != 0) {
    cpp11::stop("Could not determine time-series size (HEC-DSS status %d).",
                status);
  }
  if (number_values < 0 || quality_width < 0) {
    cpp11::stop("HEC-DSS returned invalid time-series dimensions.");
  }

  if (number_values == INT_MAX) {
    cpp11::stop("Time-series size exceeds the maximum supported array size.");
  }
  if (requested_array_size < -1) {
    cpp11::stop("Invalid requested time-series array size.");
  }
  const int array_size =
      requested_array_size == -1 ? number_values + 1
                                 : std::max(requested_array_size, 1);
  const size_t size = static_cast<size_t>(array_size);
  std::vector<int> times(std::max<size_t>(size, 1), 0);
  std::vector<double> values(std::max<size_t>(size, 1), 0.0);
  std::vector<int> quality(
      std::max<size_t>(size * static_cast<size_t>(std::max(quality_width, 1)),
                       1),
      0);
  const int cnote_size = 40;
  std::vector<char> cnotes(
      std::max<size_t>(size * static_cast<size_t>(cnote_size), 1), '\0');
  const int metadata_size = 40;
  std::vector<char> units(metadata_size, '\0');
  std::vector<char> type(metadata_size, '\0');
  std::vector<char> time_zone(metadata_size, '\0');
  int values_read = 0;
  int julian_base_date = 0;
  int time_granularity_seconds = 0;

  status = retrieve_fn(
      file, path, size_start_date, size_start_time, size_end_date,
      size_end_time, times.data(), values.data(), array_size, cnotes.data(),
      cnote_size, &values_read, quality.data(), quality_width,
      &julian_base_date, &time_granularity_seconds, units.data(),
      metadata_size, type.data(), metadata_size, time_zone.data(),
      metadata_size);
  if (status != 0) {
    cpp11::stop("Could not retrieve time series (HEC-DSS status %d).", status);
  }
  if (values_read < 0 || values_read > array_size) {
    cpp11::stop("HEC-DSS returned an invalid time-series value count.");
  }

  cpp11::writable::integers result_times(values_read);
  cpp11::writable::doubles result_values(values_read);
  for (int i = 0; i < values_read; i++) {
    result_times[i] = times[static_cast<size_t>(i)];
    result_values[i] = values[static_cast<size_t>(i)];
  }

  cpp11::writable::integers base_date(1);
  cpp11::writable::integers granularity(1);
  cpp11::writable::strings result_units(1);
  cpp11::writable::strings result_type(1);
  cpp11::writable::strings result_time_zone(1);
  base_date[0] = julian_base_date;
  granularity[0] = time_granularity_seconds;
  result_units[0] = std::string(units.data());
  result_type[0] = std::string(type.data());
  result_time_zone[0] = std::string(time_zone.data());

  cpp11::writable::list result(7);
  result[0] = cpp11::as_sexp(result_times);
  result[1] = cpp11::as_sexp(result_values);
  result[2] = cpp11::as_sexp(base_date);
  result[3] = cpp11::as_sexp(granularity);
  result[4] = cpp11::as_sexp(result_units);
  result[5] = cpp11::as_sexp(result_type);
  result[6] = cpp11::as_sexp(result_time_zone);
  result.names() = {"times", "values", "julian_base_date",
                    "time_granularity_seconds", "units", "type",
                    "time_zone"};
  return result;
}

[[cpp11::register]]
cpp11::writable::list dss_file_pd_retrieve_cpp(
    cpp11::sexp handle_sexp, cpp11::strings pathname,
    cpp11::sexp info_symbol, cpp11::sexp retrieve_symbol) {
  dss_pd_retrieve_info_fn info_fn =
      dss_symbol<dss_pd_retrieve_info_fn>(
          info_symbol, "hec_dss_pdRetrieveInfo");
  dss_pd_retrieve_fn retrieve_fn =
      dss_symbol<dss_pd_retrieve_fn>(
          retrieve_symbol, "hec_dss_pdRetrieve");
  dss_file *file = dss_get_handle(handle_sexp)->file;
  const char *path = dss_pathname(pathname);
  const int metadata_size = 4096;
  std::vector<char> units_independent(metadata_size, '\0');
  std::vector<char> units_dependent(metadata_size, '\0');
  std::vector<char> type_independent(metadata_size, '\0');
  std::vector<char> type_dependent(metadata_size, '\0');
  int number_ordinates = 0;
  int number_curves = 0;
  int labels_length = 0;

  int status = info_fn(
      file, path, &number_ordinates, &number_curves, units_independent.data(),
      metadata_size, units_dependent.data(), metadata_size,
      type_independent.data(), metadata_size, type_dependent.data(),
      metadata_size, &labels_length);
  if (status != 0) {
    cpp11::stop("Could not retrieve paired-data metadata (HEC-DSS status %d).",
                status);
  }
  if (number_ordinates < 0 || number_curves < 0 || labels_length < 0 ||
      (number_curves > 0 &&
       number_ordinates > INT_MAX / number_curves)) {
    cpp11::stop("HEC-DSS returned invalid paired-data dimensions.");
  }

  const int values_length = number_ordinates * number_curves;
  std::vector<double> ordinates(
      std::max<size_t>(static_cast<size_t>(number_ordinates), 1), 0.0);
  std::vector<double> values(
      std::max<size_t>(static_cast<size_t>(values_length), 1), 0.0);
  std::vector<char> labels(
      std::max<size_t>(static_cast<size_t>(labels_length), 1), '\0');
  std::vector<char> time_zone(metadata_size, '\0');
  int retrieved_ordinates = 0;
  int retrieved_curves = 0;

  status = retrieve_fn(
      file, path, ordinates.data(), number_ordinates, values.data(),
      values_length, &retrieved_ordinates, &retrieved_curves,
      units_independent.data(), metadata_size, type_independent.data(),
      metadata_size, units_dependent.data(), metadata_size,
      type_dependent.data(), metadata_size, labels.data(), labels_length,
      time_zone.data(), metadata_size);
  if (status != 0) {
    cpp11::stop("Could not retrieve paired data (HEC-DSS status %d).", status);
  }
  if (retrieved_ordinates != number_ordinates ||
      retrieved_curves != number_curves) {
    cpp11::stop("HEC-DSS returned inconsistent paired-data dimensions.");
  }

  int label_count = 0;
  for (int i = 0; i < labels_length; i++) {
    if (labels[static_cast<size_t>(i)] != '\0' &&
        (i == 0 || labels[static_cast<size_t>(i - 1)] == '\0')) {
      label_count++;
    }
  }
  cpp11::writable::strings result_labels(label_count);
  int label_index = 0;
  for (int i = 0; i < labels_length;) {
    if (labels[static_cast<size_t>(i)] == '\0') {
      i++;
      continue;
    }
    int end = i;
    while (end < labels_length && labels[static_cast<size_t>(end)] != '\0') {
      end++;
    }
    result_labels[label_index++] =
        std::string(labels.data() + i, labels.data() + end);
    i = end;
  }

  cpp11::writable::doubles result_ordinates(number_ordinates);
  cpp11::writable::doubles result_values(values_length);
  for (int i = 0; i < number_ordinates; i++) {
    result_ordinates[i] = ordinates[static_cast<size_t>(i)];
  }
  for (int i = 0; i < values_length; i++) {
    result_values[i] = values[static_cast<size_t>(i)];
  }
  cpp11::writable::integers curves(1);
  cpp11::writable::strings x_units(1);
  cpp11::writable::strings x_type(1);
  cpp11::writable::strings y_units(1);
  cpp11::writable::strings y_type(1);
  cpp11::writable::strings result_time_zone(1);
  curves[0] = number_curves;
  x_units[0] = std::string(units_independent.data());
  x_type[0] = std::string(type_independent.data());
  y_units[0] = std::string(units_dependent.data());
  y_type[0] = std::string(type_dependent.data());
  result_time_zone[0] = std::string(time_zone.data());

  cpp11::writable::list result(9);
  result[0] = cpp11::as_sexp(result_ordinates);
  result[1] = cpp11::as_sexp(result_values);
  result[2] = cpp11::as_sexp(curves);
  result[3] = cpp11::as_sexp(x_units);
  result[4] = cpp11::as_sexp(x_type);
  result[5] = cpp11::as_sexp(y_units);
  result[6] = cpp11::as_sexp(y_type);
  result[7] = cpp11::as_sexp(result_labels);
  result[8] = cpp11::as_sexp(result_time_zone);
  result.names() = {"ordinates", "values", "number_curves", "x_units",
                    "x_type", "y_units", "y_type", "labels", "time_zone"};
  return result;
}

[[cpp11::register]]
cpp11::writable::list dss_file_grid_retrieve_cpp(
    cpp11::sexp handle_sexp, cpp11::strings pathname,
    cpp11::sexp retrieve_symbol) {
  dss_grid_retrieve_fn retrieve_fn =
      dss_symbol<dss_grid_retrieve_fn>(
          retrieve_symbol, "hec_dss_gridRetrieve");
  dss_file *file = dss_get_handle(handle_sexp)->file;
  const char *path = dss_pathname(pathname);
  const int metadata_size = 4096;
  int type = 0;
  int data_type = 0;
  int lower_left_cell_x = 0;
  int lower_left_cell_y = 0;
  int number_cells_x = 0;
  int number_cells_y = 0;
  int number_ranges = 0;
  int srs_definition_type = 0;
  int time_zone_raw_offset = 0;
  int is_interval = 0;
  int is_time_stamped = 0;
  std::vector<char> data_units(metadata_size, '\0');
  std::vector<char> data_source(metadata_size, '\0');
  std::vector<char> srs_name(metadata_size, '\0');
  std::vector<char> srs_definition(metadata_size, '\0');
  std::vector<char> time_zone_id(metadata_size, '\0');
  float cell_size = 0.0f;
  float x_coord_zero = 0.0f;
  float y_coord_zero = 0.0f;
  float null_value = 0.0f;
  float maximum = 0.0f;
  float minimum = 0.0f;
  float mean = 0.0f;
  float unused_range = 0.0f;
  int unused_count = 0;
  float unused_data = 0.0f;

  int status = retrieve_fn(
      file, path, 0, &type, &data_type, &lower_left_cell_x,
      &lower_left_cell_y, &number_cells_x, &number_cells_y, &number_ranges,
      &srs_definition_type, &time_zone_raw_offset, &is_interval,
      &is_time_stamped, data_units.data(), metadata_size, data_source.data(),
      metadata_size, srs_name.data(), metadata_size, srs_definition.data(),
      metadata_size, time_zone_id.data(), metadata_size, &cell_size,
      &x_coord_zero, &y_coord_zero, &null_value, &maximum, &minimum, &mean,
      &unused_range, 0, &unused_count, &unused_data, 0);
  if (status != 0) {
    cpp11::stop("Could not retrieve grid metadata (HEC-DSS status %d).",
                status);
  }
  if (number_cells_x <= 0 || number_cells_y <= 0 ||
      number_cells_x > INT_MAX / number_cells_y || number_ranges < 0) {
    cpp11::stop("HEC-DSS returned invalid grid dimensions.");
  }

  const int number_cells = number_cells_x * number_cells_y;
  const int range_table_length = std::max(number_ranges * 2, 1);
  std::vector<float> range_table(static_cast<size_t>(range_table_length), 0.0f);
  std::vector<int> range_counts(
      std::max<size_t>(static_cast<size_t>(number_ranges), 1), 0);
  std::vector<float> data(static_cast<size_t>(number_cells), 0.0f);
  status = retrieve_fn(
      file, path, 1, &type, &data_type, &lower_left_cell_x,
      &lower_left_cell_y, &number_cells_x, &number_cells_y, &number_ranges,
      &srs_definition_type, &time_zone_raw_offset, &is_interval,
      &is_time_stamped, data_units.data(), metadata_size, data_source.data(),
      metadata_size, srs_name.data(), metadata_size, srs_definition.data(),
      metadata_size, time_zone_id.data(), metadata_size, &cell_size,
      &x_coord_zero, &y_coord_zero, &null_value, &maximum, &minimum, &mean,
      range_table.data(), range_table_length, range_counts.data(), data.data(),
      number_cells);
  if (status != 0) {
    cpp11::stop("Could not retrieve grid data (HEC-DSS status %d).", status);
  }

  cpp11::writable::doubles result_data(number_cells);
  for (int i = 0; i < number_cells; i++) {
    result_data[i] = data[static_cast<size_t>(i)];
  }
  cpp11::writable::integers result_type(1);
  cpp11::writable::integers result_data_type(1);
  cpp11::writable::integers result_lower_left_x(1);
  cpp11::writable::integers result_lower_left_y(1);
  cpp11::writable::integers result_number_cells_x(1);
  cpp11::writable::integers result_number_cells_y(1);
  cpp11::writable::integers result_srs_definition_type(1);
  cpp11::writable::integers result_time_zone_raw_offset(1);
  cpp11::writable::integers result_is_interval(1);
  cpp11::writable::integers result_is_time_stamped(1);
  cpp11::writable::doubles result_cell_size(1);
  cpp11::writable::doubles result_x_coord_zero(1);
  cpp11::writable::doubles result_y_coord_zero(1);
  cpp11::writable::doubles result_null_value(1);
  result_type[0] = type;
  result_data_type[0] = data_type;
  result_lower_left_x[0] = lower_left_cell_x;
  result_lower_left_y[0] = lower_left_cell_y;
  result_number_cells_x[0] = number_cells_x;
  result_number_cells_y[0] = number_cells_y;
  result_srs_definition_type[0] = srs_definition_type;
  result_time_zone_raw_offset[0] = time_zone_raw_offset;
  result_is_interval[0] = is_interval;
  result_is_time_stamped[0] = is_time_stamped;
  result_cell_size[0] = cell_size;
  result_x_coord_zero[0] = x_coord_zero;
  result_y_coord_zero[0] = y_coord_zero;
  result_null_value[0] = null_value;
  cpp11::writable::strings result_data_units(1);
  cpp11::writable::strings result_data_source(1);
  cpp11::writable::strings result_srs_name(1);
  cpp11::writable::strings result_srs_definition(1);
  cpp11::writable::strings result_time_zone_id(1);
  result_data_units[0] = std::string(data_units.data());
  result_data_source[0] = std::string(data_source.data());
  result_srs_name[0] = std::string(srs_name.data());
  result_srs_definition[0] = std::string(srs_definition.data());
  result_time_zone_id[0] = std::string(time_zone_id.data());

  cpp11::writable::list result(20);
  result[0] = cpp11::as_sexp(result_data);
  result[1] = cpp11::as_sexp(result_type);
  result[2] = cpp11::as_sexp(result_data_type);
  result[3] = cpp11::as_sexp(result_lower_left_x);
  result[4] = cpp11::as_sexp(result_lower_left_y);
  result[5] = cpp11::as_sexp(result_number_cells_x);
  result[6] = cpp11::as_sexp(result_number_cells_y);
  result[7] = cpp11::as_sexp(result_srs_definition_type);
  result[8] = cpp11::as_sexp(result_time_zone_raw_offset);
  result[9] = cpp11::as_sexp(result_is_interval);
  result[10] = cpp11::as_sexp(result_is_time_stamped);
  result[11] = cpp11::as_sexp(result_cell_size);
  result[12] = cpp11::as_sexp(result_x_coord_zero);
  result[13] = cpp11::as_sexp(result_y_coord_zero);
  result[14] = cpp11::as_sexp(result_null_value);
  result[15] = cpp11::as_sexp(result_data_units);
  result[16] = cpp11::as_sexp(result_data_source);
  result[17] = cpp11::as_sexp(result_srs_name);
  result[18] = cpp11::as_sexp(result_srs_definition);
  result[19] = cpp11::as_sexp(result_time_zone_id);
  result.names() = {
      "data", "type", "data_type", "lower_left_cell_x",
      "lower_left_cell_y", "number_cells_x", "number_cells_y",
      "srs_definition_type", "time_zone_raw_offset", "is_interval",
      "is_time_stamped", "cell_size", "x_coord_zero", "y_coord_zero",
      "null_value", "data_units", "data_source", "srs_name",
      "srs_definition", "time_zone_id"};
  return result;
}

[[cpp11::register]]
int dss_file_squeeze_cpp(cpp11::strings filename,
                         cpp11::sexp squeeze_symbol) {
  dss_squeeze_fn squeeze_fn =
      dss_symbol<dss_squeeze_fn>(
          squeeze_symbol, "hec_dss_squeeze");
  return squeeze_fn(dss_filename(filename));
}

[[cpp11::register]]
int dss_file_ts_store_regular_cpp(
    cpp11::sexp handle_sexp, cpp11::strings pathname,
    cpp11::strings start_date, cpp11::strings start_time,
    cpp11::doubles values, cpp11::integers quality, int save_as_float,
    cpp11::strings units, cpp11::strings type, cpp11::strings time_zone,
    int storage_flag, cpp11::sexp store_symbol) {
  dss_ts_store_regular_fn store_fn =
      dss_symbol<dss_ts_store_regular_fn>(
          store_symbol, "hec_dss_tsStoreRegular");
  std::vector<double> data = dss_copy_values(values, "values");
  std::vector<int> quality_data =
      dss_copy_integers(quality, "quality", true);
  if (!quality_data.empty() &&
      quality_data.size() != data.size()) {
    cpp11::stop("'quality' must be empty or have one value per observation.");
  }
  return store_fn(
      dss_get_handle(handle_sexp)->file, dss_pathname(pathname),
      dss_required_string(start_date, "start_date"),
      dss_required_string(start_time, "start_time"), data.data(),
      static_cast<int>(data.size()),
      quality_data.empty() ? nullptr : quality_data.data(),
      static_cast<int>(quality_data.size()), nullptr, 0, save_as_float,
      dss_required_string(units, "units"),
      dss_required_string(type, "type"),
      dss_required_string(time_zone, "time_zone"), storage_flag);
}

[[cpp11::register]]
int dss_file_ts_store_irregular_cpp(
    cpp11::sexp handle_sexp, cpp11::strings pathname,
    cpp11::strings start_date_base, cpp11::integers times,
    int time_granularity_seconds, cpp11::doubles values,
    cpp11::integers quality, int save_as_float, cpp11::strings units,
    cpp11::strings type, cpp11::strings time_zone, int storage_flag,
    cpp11::sexp store_symbol) {
  dss_ts_store_irregular_fn store_fn =
      dss_symbol<dss_ts_store_irregular_fn>(
          store_symbol, "hec_dss_tsStoreIrregular");
  std::vector<int> time_data = dss_copy_integers(times, "times", false);
  std::vector<double> data = dss_copy_values(values, "values");
  std::vector<int> quality_data =
      dss_copy_integers(quality, "quality", true);
  if (time_data.size() != data.size()) {
    cpp11::stop("'times' and 'values' must have the same length.");
  }
  if (!quality_data.empty() &&
      quality_data.size() != data.size()) {
    cpp11::stop("'quality' must be empty or have one value per observation.");
  }
  if (time_granularity_seconds != 1 && time_granularity_seconds != 60) {
    cpp11::stop("'time_granularity_seconds' must be 1 or 60.");
  }
  return store_fn(
      dss_get_handle(handle_sexp)->file, dss_pathname(pathname),
      dss_required_string(start_date_base, "start_date_base"),
      time_data.data(), time_granularity_seconds, data.data(),
      static_cast<int>(data.size()),
      quality_data.empty() ? nullptr : quality_data.data(),
      static_cast<int>(quality_data.size()), nullptr, 0, save_as_float,
      dss_required_string(units, "units"),
      dss_required_string(type, "type"),
      dss_required_string(time_zone, "time_zone"), storage_flag);
}

[[cpp11::register]]
int dss_file_pd_store_cpp(
    cpp11::sexp handle_sexp, cpp11::strings pathname,
    cpp11::doubles ordinates, cpp11::doubles values, int number_curves,
    cpp11::strings x_units, cpp11::strings x_type,
    cpp11::strings y_units, cpp11::strings y_type,
    cpp11::strings labels, cpp11::strings time_zone,
    cpp11::sexp store_symbol) {
  dss_pd_store_fn store_fn =
      dss_symbol<dss_pd_store_fn>(
          store_symbol, "hec_dss_pdStore");
  std::vector<double> ordinate_data =
      dss_copy_values(ordinates, "ordinates");
  std::vector<double> value_data = dss_copy_values(values, "values");
  if (number_curves < 1 ||
      ordinate_data.size() > static_cast<size_t>(INT_MAX) /
                                 static_cast<size_t>(number_curves) ||
      value_data.size() != ordinate_data.size() *
                               static_cast<size_t>(number_curves)) {
    cpp11::stop("'values' must contain one value per ordinate and curve.");
  }
  if (labels.size() != 0 &&
      labels.size() != static_cast<R_xlen_t>(number_curves)) {
    cpp11::stop("'labels' must be empty or contain one label per curve.");
  }

  std::string packed_labels;
  for (R_xlen_t i = 0; i < labels.size(); i++) {
    if (labels[i] == NA_STRING) {
      cpp11::stop("'labels' must not contain missing values.");
    }
    if (i > 0) {
      packed_labels.push_back('\0');
    }
    packed_labels += Rf_translateChar(STRING_ELT(labels.data(), i));
  }

  return store_fn(
      dss_get_handle(handle_sexp)->file, dss_pathname(pathname),
      ordinate_data.data(), static_cast<int>(ordinate_data.size()),
      value_data.data(), static_cast<int>(value_data.size()),
      static_cast<int>(ordinate_data.size()), number_curves,
      dss_required_string(x_units, "x_units"),
      dss_required_string(x_type, "x_type"),
      dss_required_string(y_units, "y_units"),
      dss_required_string(y_type, "y_type"),
      packed_labels.empty() ? nullptr : packed_labels.data(),
      static_cast<int>(packed_labels.size()),
      dss_required_string(time_zone, "time_zone"));
}

[[cpp11::register]]
int dss_file_delete_cpp(cpp11::sexp handle_sexp, cpp11::strings pathname,
                        cpp11::sexp delete_symbol) {
  dss_delete_fn delete_fn =
      dss_symbol<dss_delete_fn>(
          delete_symbol, "hec_dss_delete");
  return delete_fn(dss_get_handle(handle_sexp)->file,
                   dss_pathname(pathname));
}
