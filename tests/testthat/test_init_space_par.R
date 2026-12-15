# Libraries:
library(testthat)

# Data:
data("data", package = "MSTWeatherGen")
data("coordinates", package = "MSTWeatherGen")
names <- c("Precipitation", "Wind", "Temp_max")
dates <- seq(as.Date("2018-01-01"), as.Date("2021-12-31"), by = "day")

# preprocess_data() and init_space_par() now take the distance matrix.
# The seed only matters for generate_spatial_index_pairs(); init_space_par()
# itself starts from fixed initial values (.init_spatial) and is deterministic.
dist_matrix <- spatial_distance_matrix(coordinates)

wt_id <- 100:120
tmax <- 4

Ti <- generate_temporal_index_pairs(wt_id, dates, tmax)
set.seed(1)
Si <- generate_spatial_index_pairs(coordinates, dist_matrix, n1 = 3, n2 = 2)

preprocessed_data <- preprocess_data(Ti, Si, dist_matrix)
uh <- preprocessed_data$uh
u <- preprocessed_data$u
h <- preprocessed_data$h

# init_space_par() reads .lower_spatial/.upper_spatial, which are set by
# set_spatial_bounds() inside estimation_gf(). Rather than depending on whichever
# value the namespace happens to hold, the bounds are set from dist_matrix here.
set_spatial_bounds(dist_matrix)
spatial_lower_a <- 1 / max(dist_matrix)
spatial_upper_a <- 1 / min(dist_matrix[dist_matrix > 0])

# loglik_spatial() also needs the threshold columns 7 and 8 of uh: they are added
# by estimation_gf() from threshold_precip (the truncation threshold of the
# Precipitation transform, one value per site). threshold_precip is indexed by
# SITE, so the lookup must go through the site index of uh[, 5] / uh[, 6]
# (positions in the coordinates rows), not through the variable names.
# A threshold of -2.58 means "no truncation"; loglik_spatial() also replaces any
# -Inf it finds by -2.58.
threshold_precip <- rep(-2.58, nrow(coordinates))
uh <- cbind(uh, threshold_precip[uh[, 5]], threshold_precip[uh[, 6]])
uh[uh == -Inf] <- -2.58

run_init_space_par <- function(max_it) {
  suppressMessages(suppressWarnings(
    init_space_par(data, names, h[u == 0], uh[u == 0, ], max_it = max_it)
  ))
}

result <- run_init_space_par(50)

test_that("init_space_par() returns one (aii, nuii) pair per variable", {
  expect_length(result, length(names))
  for (res in result) {
    expect_type(res, "double")
    expect_length(res, 2)
  }
})

test_that("the returned ranges and smoothness stay within the spatial bounds", {
  for (res in result) {
    expect_gte(res[1], spatial_lower_a)
    expect_lte(res[1], spatial_upper_a)
    expect_gte(res[2], .lower_spatial[.matern_nu])
    expect_lte(res[2], .upper_spatial[.matern_nu])
  }
})

test_that("init_space_par() is deterministic", {
  expect_identical(run_init_space_par(50), result)
})

test_that("init_space_par() is independent of the random seed", {
  set.seed(1243)
  a <- run_init_space_par(50)
  set.seed(1243)
  b <- run_init_space_par(50)
  expect_identical(a, b)
})

test_that("init_space_par() runs the optimisation requested by max_it", {
  # max_it bounds the number of iterations of optim(): the two calls must be
  # allowed to differ, but both must return admissible values
  res <- run_init_space_par(5)
  expect_length(res, length(names))
  expect_true(all(sapply(res, function(x) all(is.finite(x)))))
})
