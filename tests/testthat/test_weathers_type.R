# Libraries:
library(testthat)
library(mclust)

# Data :
data("data", package = "MSTWeatherGen")
data("coordinates", package = "MSTWeatherGen")
names <- c("Precipitation", "Wind", "Temp_max")
dates <- seq(as.Date("2012-01-01"), as.Date("2022-12-31"), by = "day")
R_TEST_ALL <- as.logical(Sys.getenv("R_TEST_ALL"))

# Parameters:

# Saved results if you want to reproduce them.
# resultperm <- weather_types(
# data = data,
#  variables = c("Wind", "Temp_max"),
# dates = dates,
# n_wt = 5,
# coordinates = coordinates,
# return_plots = FALSE,
# names_units = c("m/s", "°C"),
#  dir = tempdir()
# )

n_wt <- 3

'result <- weather_types(
  data = data,
  variables = c("Wind", "Temp_max"),
  dates = dates,
  n_wt = n_wt,
  coordinates = coordinates,
  return_plots = FALSE,
  names_units = c("m/s", "°C"),
  dir = tempdir()
)'


# 0.
test_that("weather_types returns a cluster vector and works even if return_plots = FALSE", {
  expect_type(result$cluster, "double")
  expect_equal(length(result$cluster), dim(data)[1])
  expect_equal(length(unique(result$cluster)), n_wt)
  expect_true(all(result$cluster %in% 1:n_wt))
})

# 1.
test_that("Results structure", {
  expect_type(result, "list")
  expect_equal(length(result), 2)
  expect_true(is.numeric(result$cluster))
})

# 2.
test_that("test that similar results when having similiar experience, because we are fixing the seed now", {
  skip_on_cran()
  if (!R_TEST_ALL) {
    skip("skip")
  }

  set.seed(123)
  result_first <- weather_types(
    data = data,
    variables = c("Wind", "Temp_max"),
    dates = dates,
    n_wt = 5,
    coordinates = coordinates,
    return_plots = FALSE,
    names_units = c("m/s", "°C"),
    dir = tempdir()
  )

  set.seed(123)
  result_second <- weather_types(
    data = data,
    variables = c("Wind", "Temp_max"),
    dates = dates,
    n_wt = 5,
    coordinates = coordinates,
    return_plots = FALSE,
    names_units = c("m/s", "°C"),
    dir = tempdir()
  )

  expect_equal(result_first$cluster, result_second$cluster)
})


# 3.
test_that("What happened when n wt is equal to zero", {
  skip_on_cran()

  if (!R_TEST_ALL) {
    skip("skip")
  }

  expect_error(result <- weather_types(
    data = data,
    variables = c("Wind", "Temp_max"),
    dates = dates,
    n_wt = 0,
    coordinates = coordinates,
    return_plots = FALSE,
    names_units = c("m/s", "°C"),
    dir = tempdir()
  ))
})

# 4.
test_that("What happened when max nwt is equal to zero", {
  skip_on_cran()

  if (!R_TEST_ALL) {
    skip("skip")
  }
  expect_error(result <- weather_types(
    data = data,
    variables = c("Wind", "Temp_max"),
    dates = dates,
    max_number_wt = 0,
    coordinates = coordinates,
    return_plots = FALSE,
    names_units = c("m/s", "°C"),
    dir = tempdir()
  ))
})

# 5.
# Argument validation. These errors are raised before data_compression() /
# Mclust() run, so they are fast and need no R_TEST_ALL gate.
valid_input <- function(...) {
  list(
    data = data, variables = c("Wind", "Temp_max"), dates = dates,
    coordinates = coordinates, return_plots = FALSE, ...
  )
}

call_weather_types <- function(...) {
  do.call(weather_types, valid_input(...))
}

test_that("n_wt must be a positive integer (>= 1)", {
  expect_error(call_weather_types(n_wt = 0), "`n_wt` must be a positive integer")
  expect_error(call_weather_types(n_wt = -1), "`n_wt` must be a positive integer")
  expect_error(call_weather_types(n_wt = 1.5), "`n_wt` must be a positive integer")
  expect_error(call_weather_types(n_wt = NA_real_), "`n_wt` must be a positive integer")
  expect_error(call_weather_types(n_wt = numeric(0)), "`n_wt` must be a positive integer")
  expect_error(call_weather_types(n_wt = "3"), "`n_wt` must be a positive integer")
  expect_error(call_weather_types(n_wt = c(2, 0)), "`n_wt` must be a positive integer")
})

test_that("n_wt error message reports the offending value", {
  expect_error(call_weather_types(n_wt = 0), "got 0")
  expect_error(call_weather_types(n_wt = 1.5), "got 1.5")
})

test_that("max_number_wt must be a single positive integer (>= 1)", {
  expect_error(
    call_weather_types(max_number_wt = 0),
    "`max_number_wt` must be a single positive integer"
  )
  expect_error(
    call_weather_types(max_number_wt = -2),
    "`max_number_wt` must be a single positive integer"
  )
  expect_error(
    call_weather_types(max_number_wt = 2.5),
    "`max_number_wt` must be a single positive integer"
  )
  expect_error(
    call_weather_types(max_number_wt = NA_real_),
    "`max_number_wt` must be a single positive integer"
  )
  expect_error(
    call_weather_types(max_number_wt = "3"),
    "`max_number_wt` must be a single positive integer"
  )
})

test_that("max_number_wt error message reports all offending values", {
  expect_error(call_weather_types(max_number_wt = 0), "got 0")
  expect_error(call_weather_types(max_number_wt = c(2, 3)), "got 2, 3")
})

test_that("at least one of n_wt / max_number_wt must be provided", {
  expect_error(
    weather_types(
      data = data, variables = c("Wind", "Temp_max"), dates = dates,
      coordinates = coordinates, return_plots = FALSE
    ),
    "Provide either `n_wt` or `max_number_wt`."
  )
  expect_error(call_weather_types(max_number_wt = NULL), "Provide either `n_wt` or `max_number_wt`.")
})

# 6.
test_that("n_wt takes precedence over max_number_wt, which is then not validated", {
  skip_if_not_installed("mclust")

  # max_number_wt = 0 would fail validation, but n_wt is supplied so it is
  # ignored: the call must get past the argument checks (here it reaches the
  # actual clustering on a small subset of the shipped data).
  small_data <- data[1:60, , c("Wind", "Temp_max"), drop = FALSE]
  expect_no_error(
    suppressWarnings(
      weather_types(
        data = small_data,
        variables = c("Wind", "Temp_max"),
        dates = dates[1:60],
        n_wt = 2,
        max_number_wt = 0,
        coordinates = coordinates,
        return_plots = FALSE
      )
    )
  )
})
