
<!-- README.md is generated from README.Rmd. Please edit that file -->

# actipy

<!-- badges: start -->

[![R-CMD-check](https://github.com/jhuwit/actipy/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/jhuwit/actipy/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

The goal of `actipy` is to provide R wrappers for the Python
[`actipy`](https://github.com/OxWearables/actipy) package.

# Installation

## Install the Python Module

The R package uses `reticulate` to call Python. With a managed reticulate
environment, the Python dependency can be declared with:

``` r
Sys.setenv(RETICULATE_PYTHON = "managed")
reticulate::py_require("actipy", python_version = "3.10")
```

You can check whether the Python module is available with:

``` r
actipy::have_actipy()
actipy::actipy_version()
```

# Usage

## Device Files

Use `read_device()` to read and process a supported accelerometer device
file:

``` r
library(actipy)

out = read_device(
  "sample.cwa.gz",
  lowpass_hz = 20,
  calibrate_gravity = TRUE,
  detect_nonwear = TRUE,
  resample_hz = 50
)

data = out$data
info = out$info
```

## Data Frames

Use `process()` for an existing R data frame. The data frame must contain
`time`, `x`, `y`, and `z` columns.

``` r
data = data.frame(
  time = as.POSIXct("2024-01-01 00:00:00", tz = "UTC") + 0:99 / 10,
  x = 0,
  y = 0,
  z = 1
)

out = process(data, sample_rate = 10)
```
