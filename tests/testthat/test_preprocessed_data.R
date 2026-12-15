# Libraries:
library(testthat)

# Data:
data("data", package = "MSTWeatherGen")
data("coordinates", package = "MSTWeatherGen")
names <- c("Precipitation", "Wind", "Temp_max")
dates <- seq(as.Date("2018-01-01"), as.Date("2021-12-31"), by = "day")

Ns <- nrow(coordinates)
wt_id <- 100:120
tmax <- 4

# preprocess_data() now takes the distance matrix as third argument:
# (Ti, Si, dist_matrix)
dist_matrix <- spatial_distance_matrix(coordinates)

Ti <- generate_temporal_index_pairs(wt_id, dates, tmax)
set.seed(1)
Si <- generate_spatial_index_pairs(coordinates, dist_matrix, n1 = 3, n2 = 2)

res <- preprocess_data(Ti, Si, dist_matrix)

test_that("preprocess_data() returns uh, u and h", {
  expect_type(res, "list")
  expect_named(res, c("uh", "u", "h"))
  expect_true(is.matrix(res$uh))
  expect_type(res$u, "integer") # the lag column of Ti is an integer
  expect_type(res$h, "double")
})

test_that("u, h and uh all have one row per (temporal pair, spatial pair) combination", {
  npairs <- nrow(Ti) * nrow(Si)

  expect_length(res$u, npairs)
  expect_length(res$h, npairs)
  expect_equal(dim(res$uh), c(npairs, 6))
})

test_that("uh holds the temporal lag, the distance, then the two time and two site indices", {
  expect_equal(res$uh[, 1], res$u)
  expect_equal(res$uh[, 2], res$h)
  expect_equal(res$u, res$uh[, 4] - res$uh[, 3])
  expect_equal(res$h, dist_matrix[cbind(res$uh[, 5], res$uh[, 6])])
})

test_that("the rows are ordered by pairs of sites first, then by pairs of dates", {
  # preprocess_data() uses expand.grid(1:nrow(Ti), 1:nrow(Si)), which varies the
  # temporal pair fastest: u cycles while h stays constant over nrow(Ti) rows
  e <- expand.grid(seq_len(nrow(Ti)), seq_len(nrow(Si)))

  expect_equal(res$h, dist_matrix[cbind(Si[e[, 2], 1], Si[e[, 2], 2])])
  expect_equal(res$u, as.numeric(Ti[e[, 1], 3]))
})

test_that("the index columns of uh are the ones of Ti and Si", {
  e <- expand.grid(seq_len(nrow(Ti)), seq_len(nrow(Si)))

  expect_equal(res$uh[, 3], as.numeric(Ti[e[, 1], 1]))
  expect_equal(res$uh[, 4], as.numeric(Ti[e[, 1], 2]))
  expect_equal(res$uh[, 5], as.numeric(Si[e[, 2], 1]))
  expect_equal(res$uh[, 6], as.numeric(Si[e[, 2], 2]))
  expect_equal(res$u, res$uh[, 4] - res$uh[, 3])
  expect_true(all(res$u >= 0))
})

test_that("u and h contain no missing value", {
  expect_false(anyNA(res$u))
  expect_false(anyNA(res$h))
})

test_that("preprocess_data() works on minimal inputs", {
  Ti_min <- matrix(c(1, 2, 3), ncol = 3)
  Si_min <- matrix(c(1, 2), ncol = 2)
  dist_min <- matrix(c(0, 3, 3, 0), ncol = 2)

  res_min <- preprocess_data(Ti_min, Si_min, dist_min)

  expect_equal(res_min$u, 3)
  expect_equal(res_min$h, 3)
  expect_equal(dim(res_min$uh), c(1, 6))
})

test_that("preprocess_data() errors on malformed Ti or Si", {
  Ti_bad <- matrix(1:4, ncol = 2) # not enough columns
  Si_bad <- matrix(1:3, ncol = 1) # not enough columns

  expect_error(preprocess_data(Ti_bad, Si, dist_matrix))
  expect_error(preprocess_data(Ti, Si_bad, dist_matrix))
})
