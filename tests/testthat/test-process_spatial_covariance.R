# Libraries:
library(testthat)

# Data:
data("data", package = "MSTWeatherGen")
data("coordinates", package = "MSTWeatherGen")
names <- c("Precipitation", "Wind", "Temp_max")
dates <- seq(as.Date("2018-01-01"), as.Date("2021-12-31"), by = "day")

# Distances are now an explicit argument of process_spatial_covariance().
dist_matrix <- spatial_distance_matrix(coordinates)

wt_id <- 2:100

# distance threshold selected by the function: the 2/3 point of the sorted
# distances, zero excluded (see process_spatial_covariance())
dist_grid <- sort(unique(floor(dist_matrix)))
dist_grid <- dist_grid[dist_grid > 0]
start_at_dist <- dist_grid[round(length(dist_grid) / 1.5)]

# One call reused by the tests: the function is deterministic
cov_spatial <- process_spatial_covariance(data, dates, dist_matrix, wt_id, names)

# --- Tests ---

test_that("process_spatial_covariance() returns one row per variable pair", {
  ep <- generate_variable_index_pairs(names)

  expect_s3_class(cov_spatial, "data.frame")
  expect_equal(nrow(cov_spatial), nrow(ep))
  expect_named(cov_spatial, c("lagtime", "dist", "cov", "v", "v1", "v2"))
})

test_that("all rows are at lag 0 and at the single 2/3-distance threshold", {
  expect_true(all(cov_spatial$lagtime == 0))
  expect_equal(unique(cov_spatial$dist), start_at_dist)
})

test_that("each variable pair is covered exactly once", {
  ep <- generate_variable_index_pairs(names)
  key <- paste(cov_spatial$v1, cov_spatial$v2, sep = "-")

  expect_setequal(key, paste(ep$v1, ep$v2, sep = "-"))
  expect_equal(length(unique(key)), nrow(cov_spatial))
})

test_that("the v column is v1-v2", {
  expect_equal(cov_spatial$v, paste(cov_spatial$v1, cov_spatial$v2, sep = "-"))
})

test_that("cov values are finite", {
  expect_true(all(is.finite(cov_spatial$cov)))
})

test_that("self pairs (v1 == v2) are variances, hence non-negative", {
  self <- cov_spatial[cov_spatial$v1 == cov_spatial$v2, ]
  expect_equal(nrow(self), length(names))
  expect_true(all(self$cov >= 0))
})

test_that("process_spatial_covariance() agrees with direct spatial_tail_covariance() calls", {
  ep <- generate_variable_index_pairs(names)

  for (i in seq_len(nrow(ep))) {
    variable <- unlist(ep[i, ])
    cov_direct <- spatial_tail_covariance(
      data = data[, , variable], wt_id = wt_id,
      dist_matrix = dist_matrix, dist_threshold = start_at_dist
    )$cov
    expect_equal(cov_spatial$cov[i], cov_direct, tolerance = 1e-12)
  }
})

test_that("the distance grid follows the dist_matrix given, not the coordinates", {
  # Great-circle distances in km give a different grid from euclidean degrees
  dist_matrix_km <- spatial_distance_matrix(coordinates, use_euclidean = FALSE)
  cov_km <- process_spatial_covariance(data, dates, dist_matrix_km, wt_id, names)

  expect_true(max(cov_km$dist) > 10 * max(cov_spatial$dist))
  expect_false(isTRUE(all.equal(cov_km$cov, cov_spatial$cov)))
})

test_that("process_spatial_covariance() works with a subset of variables", {
  names2 <- c("Precipitation", "Wind")
  cov_df <- process_spatial_covariance(data, dates, dist_matrix, wt_id, names2)
  ep2 <- generate_variable_index_pairs(names2)

  expect_equal(nrow(cov_df), nrow(ep2))
  expect_setequal(
    paste(cov_df$v1, cov_df$v2, sep = "-"),
    paste(ep2$v1, ep2$v2, sep = "-")
  )
})
