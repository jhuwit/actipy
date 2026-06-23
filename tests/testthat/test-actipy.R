test_that("renamer replaces selected column names", {
  data = data.frame(a = 1, b = 2, c = 3)

  expect_named(
    actipy:::renamer(data, old = c("a", "c"), new = c("x", "z")),
    c("x", "b", "z")
  )
  expect_error(
    actipy:::renamer(data, old = c("a", "b"), new = "x")
  )
})

test_that("actipy_rename_data normalizes required accelerometer columns", {
  time = as.POSIXct("2024-01-01 00:00:00", tz = "UTC")

  data = data.frame(time = time, x = 1, y = 2, z = 3, extra = 4)
  expect_named(
    actipy:::actipy_rename_data(data),
    c("time", "x", "y", "z", "extra")
  )

  header_timestamp = data.frame(
    HEADER_TIME_STAMP = time,
    X = 1,
    Y = 2,
    Z = 3
  )
  expect_named(
    actipy:::actipy_rename_data(header_timestamp),
    c("time", "x", "y", "z")
  )

  already_named = data.frame(
    HEADER_TIMESTAMP = time,
    X = 1,
    Y = 2,
    Z = 3
  )
  expect_named(
    actipy:::actipy_rename_data(already_named),
    c("time", "x", "y", "z")
  )

  expect_error(actipy:::actipy_rename_data(list(x = 1)))
  expect_error(actipy:::actipy_rename_data(data.frame(x = 1, y = 2, z = 3)))
})

test_that("actipy_write_csv writes normalized timestamps", {
  data = data.frame(
    TIME = as.POSIXct("2024-01-01 00:00:00.123", tz = "UTC"),
    X = 1,
    Y = 2,
    Z = 3
  )
  path = actipy:::actipy_write_csv(data)

  expect_true(file.exists(path))
  expect_match(readLines(path)[2], "2024-01-01 00:00:00\\.\\d{3},1,2,3")
})

test_that("null-or validators accept NULL and validate values", {
  expect_true(actipy:::null_or_string(NULL))
  expect_true(actipy:::null_or_string("x"))
  expect_false(actipy:::null_or_string(c("x", "y")))

  expect_true(actipy:::null_or_count(NULL))
  expect_true(actipy:::null_or_count(1))
  expect_false(actipy:::null_or_count(1.5))

  expect_true(actipy:::null_or_logical(NULL))
  expect_true(actipy:::null_or_logical(TRUE))
  expect_false(actipy:::null_or_logical(c(TRUE, FALSE)))

  expect_true(actipy:::null_or_numeric(NULL))
  expect_true(actipy:::null_or_numeric(1.5))
  expect_false(actipy:::null_or_numeric("x"))

  expect_true(actipy:::null_or_false(NULL))
  expect_true(actipy:::null_or_false(FALSE))
  expect_false(actipy:::null_or_false(TRUE))
})

test_that("module helpers query reticulate state", {
  testthat::local_mocked_bindings(
    py_module_available = function(module) identical(module, "numpy"),
    py_list_packages = function() {
      data.frame(package = "numpy", version = "1.2.3")
    },
    .package = "reticulate"
  )

  expect_true(actipy:::module_version("numpy") == "1.2.3")
  expect_error(actipy:::module_version("missing"), "missing is not installed")
  expect_false(have_actipy())
})

test_that("actipy_check validates module availability", {
  testthat::local_mocked_bindings(
    have_actipy = function() TRUE,
    actipy_version = function() "3.8.0",
    .package = "actipy"
  )
  expect_true(actipy_check())

  testthat::local_mocked_bindings(
    have_actipy = function() FALSE,
    actipy_version = function() "3.8.0",
    .package = "actipy"
  )
  expect_false(actipy_check())

  testthat::local_mocked_bindings(
    have_actipy = function() TRUE,
    actipy_version = function() stop("unavailable"),
    .package = "actipy"
  )
  expect_false(actipy_check())
})

test_that("actipy_version delegates to module_version", {
  testthat::local_mocked_bindings(
    module_version = function(module) paste0(module, "-version"),
    .package = "actipy"
  )
  expect_equal(actipy_version(), "actipy-version")
})

test_that("actipy import helpers delegate to reticulate", {
  captured = list()

  testthat::local_mocked_bindings(
    import = function(module, convert = TRUE) {
      captured[[length(captured) + 1L]] <<- list(
        module = module,
        convert = convert
      )
      paste0(module, "-module")
    },
    .package = "reticulate"
  )

  expect_equal(actipy:::actipy_import(convert = FALSE), "actipy-module")
  expect_equal(
    actipy:::actipy_reader_import(convert = FALSE),
    "actipy.reader-module"
  )
  expect_equal(
    captured,
    list(
      list(module = "actipy", convert = FALSE),
      list(module = "actipy.reader", convert = FALSE)
    )
  )
})

test_that("actipy_reset_index names and resets a DataFrame index", {
  data = new.env(parent = emptyenv())
  data$index = new.env(parent = emptyenv())
  data$reset_index = function() {
    expect_equal(data$index$name, "time")
    "reset-data"
  }

  expect_equal(actipy:::actipy_reset_index(data), "reset-data")
})

test_that("actipy_data_to_r resets a Python DataFrame index to time", {
  py_data = list(pandas = TRUE)
  class(py_data) = "python.builtin.object"
  reset_data = list(time = "2024-01-01 00:00:00", x = 1)
  class(reset_data) = "python.builtin.object"

  testthat::local_mocked_bindings(
    py_has_attr = function(x, name) {
      identical(x, py_data) && identical(name, "reset_index")
    },
    py_to_r = function(x) {
      x = unclass(x)
      data.frame(
        time = as.POSIXct(x$time, tz = "UTC"),
        x = x$x
      )
    },
    .package = "reticulate"
  )
  testthat::local_mocked_bindings(
    actipy_reset_index = function(data) {
      expect_identical(data, py_data)
      reset_data
    },
    .package = "actipy"
  )

  result = actipy:::actipy_data_to_r(py_data)

  expect_s3_class(result, "data.frame")
  expect_named(result, c("time", "x"))
  expect_s3_class(result$time, "POSIXct")
})

test_that("actipy_tuple_to_list extracts Python tuples with zero-based indexes", {
  result_tuple = list("python-data", "python-info")
  class(result_tuple) = c("python.builtin.tuple", "python.builtin.object")

  testthat::local_mocked_bindings(
    py_get_item = function(x, i) {
      expect_identical(x, result_tuple)
      unclass(x)[[i + 1L]]
    },
    .package = "reticulate"
  )

  result = actipy:::actipy_tuple_to_list(result_tuple)

  expect_equal(result$data, "python-data")
  expect_equal(result$info, "python-info")
})

test_that("actipy_to_pandas returns Python objects unchanged", {
  py_data = list(pandas = TRUE)
  class(py_data) = "python.builtin.object"

  expect_identical(actipy:::actipy_to_pandas(py_data), py_data)
})

test_that("actipy_to_pandas converts R data frames to indexed pandas data", {
  captured = list()
  py_data = new.env(parent = emptyenv())
  py_data$`__getitem__` = function(name) {
    captured$getitem <<- name
    "time-column"
  }
  py_data$`__setitem__` = function(name, value) {
    captured$setitem <<- list(name = name, value = value)
    invisible(NULL)
  }
  py_data$set_index = function(name) {
    captured$index <<- name
    "indexed-data"
  }

  testthat::local_mocked_bindings(
    import = function(module, convert = TRUE) {
      expect_equal(module, "pandas")
      expect_false(convert)
      list(to_datetime = function(x) paste0("datetime-", x))
    },
    r_to_py = function(x) {
      captured$r_data <<- x
      py_data
    },
    .package = "reticulate"
  )

  data = data.frame(
    time = as.POSIXct("2024-01-01 00:00:00", tz = "UTC"),
    x = 1,
    y = 2,
    z = 3
  )

  expect_equal(actipy:::actipy_to_pandas(data), "indexed-data")
  expect_equal(captured$getitem, "time")
  expect_equal(captured$setitem$name, "time")
  expect_equal(captured$setitem$value, "datetime-time-column")
  expect_equal(captured$index, "time")
  expect_equal(captured$r_data, data)
})

test_that("read_device delegates to actipy.read_device", {
  captured = NULL
  input = tempfile(fileext = ".cwa")
  writeLines("device", input)

  testthat::local_mocked_bindings(
    actipy_import = function(convert = TRUE) {
      expect_false(convert)
      list(read_device = function(...) {
        captured <<- list(...)
        list("data", list(Device = "test"))
      })
    },
    .package = "actipy"
  )

  result = acti_py_read_device(
    input,
    lowpass_hz = FALSE,
    calibrate_gravity = FALSE,
    detect_nonwear = FALSE,
    resample_hz = 50,
    start_time = "2024-01-01 00:00:00",
    end_time = "2024-01-02 00:00:00",
    skipdays = 1L,
    cutdays = 2L,
    start_first_complete_minute = TRUE,
    calibrate_gravity_kwargs = list(stdtol_min = 0.01),
    flag_nonwear_kwargs = list(patience = "60m"),
    verbose = FALSE
  )

  expect_equal(result$data, "data")
  expect_equal(result$info$Device, "test")
  expect_equal(captured$input_file, normalizePath(input, winslash = "/"))
  expect_false(captured$lowpass_hz)
  expect_false(captured$calibrate_gravity)
  expect_false(captured$detect_nonwear)
  expect_equal(captured$resample_hz, 50)
  expect_equal(captured$start_time, "2024-01-01 00:00:00")
  expect_equal(captured$end_time, "2024-01-02 00:00:00")
  expect_equal(captured$skipdays, 1)
  expect_equal(captured$cutdays, 2)
  expect_true(captured$start_first_complete_minute)
  expect_equal(captured$calibrate_gravity_kwargs$stdtol_min, 0.01)
  expect_equal(captured$flag_nonwear_kwargs$patience, "60m")
  expect_false(captured$verbose)
})

test_that("acti_py_read_device_basic delegates to actipy._read_device", {
  captured = NULL
  input = tempfile(fileext = ".cwa")
  writeLines("device", input)

  testthat::local_mocked_bindings(
    actipy_reader_import = function(convert = TRUE) {
      expect_false(convert)
      list(`_read_device` = function(input_file, verbose) {
        captured <<- list(input_file = input_file, verbose = verbose)
        list("raw-data", list(Device = "test"))
      })
    },
    .package = "actipy"
  )

  result = acti_py_read_device_basic(input, verbose = FALSE)

  expect_equal(result$data, "raw-data")
  expect_equal(result$info$Device, "test")
  expect_equal(captured$input_file, normalizePath(input, winslash = "/"))
  expect_false(captured$verbose)
})

test_that("process converts data and delegates to actipy.process", {
  captured = NULL
  py_data = list(pandas = TRUE)
  class(py_data) = "python.builtin.object"

  testthat::local_mocked_bindings(
    actipy_to_pandas = function(data) {
      captured$data_in <<- data
      py_data
    },
    actipy_import = function(convert = TRUE) {
      expect_false(convert)
      list(process = function(...) {
        captured$args <<- list(...)
        list("processed", list(SampleRate = 10))
      })
    },
    .package = "actipy"
  )

  data = data.frame(
    time = as.POSIXct("2024-01-01 00:00:00", tz = "UTC"),
    x = 1,
    y = 2,
    z = 3
  )

  result = acti_py_process(data, sample_rate = 10, detect_nonwear = FALSE)

  expect_equal(captured$data_in, data)
  expect_identical(captured$args$data, py_data)
  expect_equal(captured$args$sample_rate, 10)
  expect_false(captured$args$detect_nonwear)
  expect_equal(result$data, "processed")
  expect_equal(result$info$SampleRate, 10)
})

test_that("process infers sample rate when omitted", {
  captured = NULL
  py_data = list(pandas = TRUE)
  class(py_data) = "python.builtin.object"

  testthat::local_mocked_bindings(
    get_sample_rate = function(data, sample_rate = NULL) {
      expect_null(sample_rate)
      expect_s3_class(data, "data.frame")
      25
    },
    .package = "actibase"
  )
  testthat::local_mocked_bindings(
    actipy_to_pandas = function(data) py_data,
    actipy_import = function(convert = TRUE) {
      expect_false(convert)
      list(process = function(...) {
        captured <<- list(...)
        list("processed", list(SampleRate = 25))
      })
    },
    .package = "actipy"
  )

  data = data.frame(
    time = as.POSIXct("2024-01-01 00:00:00", tz = "UTC") + 0:9,
    x = 1,
    y = 2,
    z = 3
  )

  result = acti_py_process(data, detect_nonwear = FALSE)

  expect_equal(captured$sample_rate, 25)
  expect_equal(result$info$SampleRate, 25)
})

test_that("wrappers validate arguments before invoking Python", {
  expect_error(acti_py_read_device("missing.csv"))
  expect_error(acti_py_read_device(tempfile(), lowpass_hz = "20"))
  expect_error(acti_py_read_device(tempfile(), skipdays = 1.5))
  expect_error(acti_py_read_device_basic("missing.csv"))
  expect_error(acti_py_read_device_basic(tempfile(), verbose = c(TRUE, FALSE)))

  expect_error(acti_py_process(data.frame(), sample_rate = 0))
  expect_error(acti_py_process(data.frame(), sample_rate = "10"))
  expect_error(acti_py_process(
    data.frame(time = Sys.time(), x = 1, y = 2, z = 3),
    sample_rate = 10,
    detect_nonwear = c(TRUE, FALSE)
  ))
})

test_that(".onLoad declares the Python dependency", {
  captured = NULL

  testthat::local_mocked_bindings(
    py_require = function(packages, python_version) {
      captured <<- list(packages = packages, python_version = python_version)
      invisible(NULL)
    },
    .package = "reticulate"
  )

  actipy:::.onLoad(tempdir(), "actipy")

  expect_equal(captured$packages, "actipy")
  expect_equal(captured$python_version, "3.10")
})
