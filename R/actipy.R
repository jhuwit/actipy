renamer = function(data, old, new) {
  stopifnot(length(old) == length(new))
  cn = colnames(data)
  cn[cn %in% old] = new
  colnames(data) = cn
  data
}

actipy_rename_data = function(data) {
  assertthat::assert_that(
    is.data.frame(data)
  )
  colnames(data) = tolower(colnames(data))
  cn = colnames(data)

  if ("header_timestamp" %in% cn && !"time" %in% cn) {
    data = renamer(data, old = "header_timestamp", new = "time")
  }
  if ("header_time_stamp" %in% cn && !"time" %in% cn) {
    data = renamer(data, old = "header_time_stamp", new = "time")
  }
  stopifnot(all(c("time", "x", "y", "z") %in% colnames(data)))
  data
}

actipy_write_csv = function(data, path = tempfile(fileext = ".csv")) {
  data = actipy_rename_data(data = data)
  opts = options()
  on.exit(options(opts), add = TRUE)
  options(digits.secs = 3)
  data$time = format(data$time, "%Y-%m-%d %H:%M:%OS3")
  readr::write_csv(x = data, file = path, progress = FALSE)
  return(path)
}

null_or_string = function(x) {
  is.null(x) || assertthat::is.string(x)
}

null_or_count = function(x) {
  is.null(x) || assertthat::is.count(x)
}

null_or_logical = function(x) {
  is.null(x) || assertthat::is.flag(x)
}

null_or_numeric = function(x) {
  is.null(x) || assertthat::is.number(x)
}

null_or_false = function(x) {
  is.null(x) || identical(x, FALSE)
}

actipy_import = function(convert = TRUE) {
  reticulate::import("actipy", convert = convert)
}

actipy_reader_import = function(convert = TRUE) {
  reticulate::import("actipy.reader", convert = convert)
}

py_to_r_if_needed = function(x) {
  if (inherits(x, "python.builtin.object")) {
    reticulate::py_to_r(x)
  } else {
    x
  }
}

actipy_reset_index = function(data) {
  data$index$name = "time"
  data$reset_index()
}

actipy_build_kwargs = function(
    lowpass_hz = 20,
    calibrate_gravity = TRUE,
    detect_nonwear = TRUE,
    resample_hz = "uniform",
    start_first_complete_minute = FALSE,
    calibrate_gravity_kwargs = NULL,
    flag_nonwear_kwargs = NULL,
    verbose = TRUE
) {
  assertthat::assert_that(
    null_or_numeric(lowpass_hz) || null_or_false(lowpass_hz),
    null_or_logical(calibrate_gravity),
    null_or_logical(detect_nonwear),
    null_or_string(resample_hz) || null_or_numeric(resample_hz) ||
      null_or_false(resample_hz),
    null_or_logical(start_first_complete_minute),
    is.null(calibrate_gravity_kwargs) || is.list(calibrate_gravity_kwargs),
    is.null(flag_nonwear_kwargs) || is.list(flag_nonwear_kwargs),
    null_or_logical(verbose)
  )

  list(
    lowpass_hz = lowpass_hz,
    calibrate_gravity = calibrate_gravity,
    detect_nonwear = detect_nonwear,
    resample_hz = resample_hz,
    start_first_complete_minute = start_first_complete_minute,
    calibrate_gravity_kwargs = calibrate_gravity_kwargs,
    flag_nonwear_kwargs = flag_nonwear_kwargs,
    verbose = verbose
  )
}

actipy_data_to_r = function(data) {
  if (!inherits(data, "python.builtin.object")) {
    return(data)
  }
  if (reticulate::py_has_attr(data, "reset_index")) {
    data = actipy_reset_index(data)
  }
  py_to_r_if_needed(data)
}

actipy_tuple_to_list = function(result) {
  if (inherits(result, "python.builtin.tuple")) {
    data = reticulate::py_get_item(result, 0L)
    info = reticulate::py_get_item(result, 1L)
  } else {
    data = result[[1]]
    info = result[[2]]
  }
  list(
    data = actipy_data_to_r(data),
    info = py_to_r_if_needed(info)
  )
}

actipy_to_pandas = function(data) {
  if (inherits(data, "python.builtin.object")) {
    return(data)
  }

  data = actipy_rename_data(data)
  pd = reticulate::import("pandas", convert = FALSE)
  py_data = reticulate::r_to_py(data)
  py_data$`__setitem__`("time", pd$to_datetime(py_data$`__getitem__`("time")))
  py_data$set_index("time")
}

#' Read an Accelerometer Device File Without Processing
#'
#' @param input_file Path to an accelerometer file.
#' @param verbose Print progress messages from `actipy`.
#'
#' @return A list with `data` and `info` elements returned by Python
#' `actipy._read_device()`.
#' @export
#'
#' @examples
#' \dontrun{
#' out = acti_py_read_device_basic(
#'   system.file("extdata/ax3_testfile.cwa.gz", package = "actipy")
#' )
#' }
acti_py_read_device_basic = function(
    input_file,
    verbose = TRUE
) {
  assertthat::assert_that(
    assertthat::is.string(input_file),
    assertthat::is.readable(input_file),
    null_or_logical(verbose)
  )

  input_file = normalizePath(path.expand(input_file), winslash = "/")
  reader = actipy_reader_import(convert = FALSE)
  actipy_tuple_to_list(reader$`_read_device`(input_file, verbose))
}

#' Read and Process an Accelerometer Device File
#'
#' @param input_file Path to an accelerometer file. `actipy` supports CWA,
#' GT3X, GENEActiv BIN, Matrix BIN, and compressed files.
#' @param lowpass_hz Cutoff frequency in Hz for the low-pass filter. Set to
#' `NULL` or `FALSE` to disable.
#' @param calibrate_gravity Perform gravity calibration.
#' @param detect_nonwear Detect and flag non-wear periods.
#' @param resample_hz Target resampling frequency. Use `"uniform"` to fix
#' sampling errors at the device sample rate. Set to `NULL` or `FALSE` to
#' disable.
#' @param start_time Optional start time to read, as an ISO-like string or
#' Python-compatible datetime.
#' @param end_time Optional end time to read, as an ISO-like string or
#' Python-compatible datetime.
#' @param skipdays Number of days to skip from the beginning.
#' @param cutdays Number of days to cut from the end.
#' @param start_first_complete_minute Start at the first complete minute.
#' @param calibrate_gravity_kwargs Optional named list of extra arguments for
#' `actipy` gravity calibration.
#' @param flag_nonwear_kwargs Optional named list of extra arguments for
#' `actipy` non-wear detection.
#' @param verbose Print progress messages from `actipy`.
#'
#' @return A list with `data` and `info` elements returned by Python
#' `actipy.read_device()`.
#' @export
#'
#' @examples
#' \dontrun{
#' out = acti_py_read_device(system.file("extdata/ax3_testfile.cwa.gz", package = "actipy"))
#' }
acti_py_read_device = function(
    input_file,
    lowpass_hz = 20L,
    calibrate_gravity = TRUE,
    detect_nonwear = TRUE,
    resample_hz = "uniform",
    start_time = NULL,
    end_time = NULL,
    skipdays = 0L,
    cutdays = 0L,
    start_first_complete_minute = FALSE,
    calibrate_gravity_kwargs = NULL,
    flag_nonwear_kwargs = NULL,
    verbose = TRUE
) {
  assertthat::assert_that(
    assertthat::is.string(input_file),
    assertthat::is.readable(input_file),
    null_or_string(start_time),
    null_or_string(end_time),
    is.integer(skipdays) && assertthat::is.scalar(skipdays),
    is.integer(cutdays) && assertthat::is.scalar(cutdays)
  )

  input_file = normalizePath(path.expand(input_file), winslash = "/")
  kwargs = actipy_build_kwargs(
    lowpass_hz = lowpass_hz,
    calibrate_gravity = calibrate_gravity,
    detect_nonwear = detect_nonwear,
    resample_hz = resample_hz,
    start_first_complete_minute = start_first_complete_minute,
    calibrate_gravity_kwargs = calibrate_gravity_kwargs,
    flag_nonwear_kwargs = flag_nonwear_kwargs,
    verbose = verbose
  )
  kwargs$input_file = input_file
  kwargs$start_time = start_time
  kwargs$end_time = end_time
  kwargs$skipdays = skipdays
  kwargs$cutdays = cutdays

  ac = actipy_import(convert = FALSE)
  actipy_tuple_to_list(do.call(ac$read_device, kwargs))
}

#' Process an Accelerometer Time Series
#'
#' @param data A data frame with `time`, `x`, `y`, and `z` columns, or a
#' Python pandas DataFrame with a DatetimeIndex.
#' @param sample_rate Sample rate in Hz.
#' @inheritParams acti_py_read_device
#'
#' @return A list with `data` and `info` elements returned by Python
#' `actipy.process()`.
#' @export
#'
#' @examples
#' \donttest{
#' data = data.frame(
#'   time = as.POSIXct("2024-01-01 00:00:00", tz = "UTC") + 0:99 / 10,
#'   x = 0,
#'   y = 0,
#'   z = 1
#' )
#' if (actipy_check()) {
#'  out = acti_py_process(data, sample_rate = 10)
#'  file = system.file("extdata/ax3_testfile.cwa.gz", package = "actipy")
#'  out = acti_py_read_device(file,
#'      lowpass_hz = FALSE,
#'      calibrate_gravity = FALSE,
#'      detect_nonwear = FALSE,
#'      resample_hz = FALSE)
#'   sample_rate = out$info$SampleRate
#'   data = out$data
#'  out = acti_py_process(data, sample_rate = sample_rate)
#' }
#' }
acti_py_process = function(
    data,
    sample_rate = NULL,
    lowpass_hz = 20L,
    calibrate_gravity = TRUE,
    detect_nonwear = TRUE,
    resample_hz = "uniform",
    start_first_complete_minute = FALSE,
    calibrate_gravity_kwargs = NULL,
    flag_nonwear_kwargs = NULL,
    verbose = TRUE
) {
  if (is.null(sample_rate)) {
    sample_rate = actibase::get_sample_rate(data, sample_rate = sample_rate)
  }
  assertthat::assert_that(
    assertthat::is.number(sample_rate),
    sample_rate > 0
  )
  kwargs = actipy_build_kwargs(
    lowpass_hz = lowpass_hz,
    calibrate_gravity = calibrate_gravity,
    detect_nonwear = detect_nonwear,
    resample_hz = resample_hz,
    start_first_complete_minute = start_first_complete_minute,
    calibrate_gravity_kwargs = calibrate_gravity_kwargs,
    flag_nonwear_kwargs = flag_nonwear_kwargs,
    verbose = verbose
  )
  kwargs$data = actipy_to_pandas(data)
  kwargs$sample_rate = sample_rate

  ac = actipy_import(convert = FALSE)
  actipy_tuple_to_list(do.call(ac$process, kwargs))
}
