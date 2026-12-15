# Libraries:
library(testthat)

data("coordinates", package = "MSTWeatherGen")

# set_spatial_bounds() now takes the distance matrix itself (it used to take the
# coordinates and build its own matrix), and it modifies the package namespace.
# Every test therefore works on a local matrix and restores .lower/.upper/
# .lower_spatial/.upper_spatial afterwards.
#
# Renewable values come from this helper, read from the namespace (the defaults
# in R/parameters.R cannot be reached through ::: since `.lower` is an object,
# not a function). Note: "ds" is not usable as a variable name here,
# lubridate::ds() masks it.
ns <- getNamespace("MSTWeatherGen")
save_bounds <- function() {
  list(
    lower = get(".lower", envir = ns),
    upper = get(".upper", envir = ns),
    lower_spatial = get(".lower_spatial", envir = ns),
    upper_spatial = get(".upper_spatial", envir = ns)
  )
}
# Run `code` in the calling frame (a formula), restoring the bounds afterwards.
with_clean_bounds <- function(code) {
  before <- save_bounds()
  withr::defer(
    {
      assignInNamespace(".lower", before$lower, ns = "MSTWeatherGen")
      assignInNamespace(".upper", before$upper, ns = "MSTWeatherGen")
      assignInNamespace(".lower_spatial", before$lower_spatial, ns = "MSTWeatherGen")
      assignInNamespace(".upper_spatial", before$upper_spatial, ns = "MSTWeatherGen")
    },
    envir = parent.frame()
  )
  eval(code, envir = parent.frame())
}

# A simple 1-D layout: distances 1, 2 and 3 (in whatever unit)
dist_matrix <- as.matrix(stats::dist(data.frame(longitude = c(0, 1, 3), latitude = c(0, 0, 0))))
dst_min <- min(dist_matrix[dist_matrix > 0])
dst_max <- max(dist_matrix)

test_that("the 1/dst bounds are written to aii, ajj and the Matérn range", {
  with_clean_bounds(quote(set_spatial_bounds(dist_matrix)))

  expect_equal(get(".lower", envir = ns)[.aii], 1 / dst_max)
  expect_equal(get(".lower", envir = ns)[.ajj], 1 / dst_max)
  expect_equal(get(".upper", envir = ns)[.aii], 1 / dst_min)
  expect_equal(get(".upper", envir = ns)[.ajj], 1 / dst_min)
  expect_equal(get(".lower_spatial", envir = ns)[.matern_a], 1 / dst_max)
  expect_equal(get(".upper_spatial", envir = ns)[.matern_a], 1 / dst_min)
})

test_that("set_spatial_bounds() leaves the other bounds untouched", {
  before <- save_bounds()
  with_clean_bounds(quote(set_spatial_bounds(dist_matrix)))

  others <- setdiff(seq_along(before$lower), c(.aii, .ajj))
  expect_equal(get(".lower", envir = ns)[others], before$lower[others])
  expect_equal(get(".upper", envir = ns)[others], before$upper[others])
  expect_equal(get(".lower_spatial", envir = ns)[.matern_nu], before$lower_spatial[.matern_nu])
  expect_equal(get(".upper_spatial", envir = ns)[.matern_nu], before$upper_spatial[.matern_nu])
})

test_that("the bounds follow the scale of the distance matrix given", {
  with_clean_bounds(quote({
    set_spatial_bounds(matrix(c(0, 1, 1, 0), 2))
    close_units <- c(
      lower = get(".lower", envir = ns)[.aii],
      upper = get(".upper", envir = ns)[.aii]
    )
    set_spatial_bounds(matrix(c(0, 10, 10, 0), 2))
    far_units <- c(
      lower = get(".lower", envir = ns)[.aii],
      upper = get(".upper", envir = ns)[.aii]
    )
  }))

  expect_equal(unname(close_units), c(1, 1))
  expect_equal(unname(far_units), c(0.1, 0.1))
})

test_that("the zero distances of the diagonal are excluded from dst_min", {
  # only the bounds derived from the distances are checked: .upper[.rho2ij] is
  # Inf by design in parameters.R
  with_clean_bounds(quote(set_spatial_bounds(dist_matrix)))

  expect_equal(get(".upper", envir = ns)[.aii], 1 / dst_min) # not 1 / 0
  expect_true(is.finite(get(".upper", envir = ns)[.aii]))
  expect_true(is.finite(get(".upper_spatial", envir = ns)[.matern_a]))
})
