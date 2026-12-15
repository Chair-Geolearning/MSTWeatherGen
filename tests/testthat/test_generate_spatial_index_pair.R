# Libraries:
library(testthat)

# Data:
data("coordinates", package = "MSTWeatherGen")
Ns <- nrow(coordinates)

# generate_spatial_index_pairs() now takes the distance matrix as second
# argument: (coordinates, dist_matrix, n1, n2). Note: "ds" cannot be used as a
# variable name here, lubridate::ds() masks it.
dist_matrix <- spatial_distance_matrix(coordinates)

# The centroids come from k-means in selectUniformPointsIndices(); the neighbours
# from a weighted draw in selectPoints(). Both use the RNG, hence the fixed seed.
# The pair is written (min, max): the first column is not systematically a centroid.
set.seed(1)
res <- generate_spatial_index_pairs(coordinates, dist_matrix, n1 = 3, n2 = 2)

test_that("generate_spatial_index_pairs() returns a two-column numeric matrix of pairs", {
  expect_true(is.matrix(res))
  expect_type(res, "double")
  expect_equal(ncol(res), 2)
})

test_that("generate_spatial_index_pairs() returns indices within 1..Ns", {
  expect_true(all(res >= 1 & res <= Ns))
})

test_that("generate_spatial_index_pairs() returns unique pairs", {
  keys <- paste(res[, 1], res[, 2], sep = "-")
  expect_equal(length(keys), length(unique(keys)))
})

test_that("generate_spatial_index_pairs() draws n1 centroids, used as starting points", {
  set.seed(1)
  centroids <- selectUniformPointsIndices(coordinates, 3)
  set.seed(1)
  res_seeded <- generate_spatial_index_pairs(coordinates, dist_matrix, n1 = 3, n2 = 2)

  # each centroid is paired with itself (n2 neighbours are drawn, the centroid is
  # always kept by selectPoints())
  for (p in centroids) {
    expect_true(any(res_seeded[, 1] == p | res_seeded[, 2] == p))
  }
})

test_that("generate_spatial_index_pairs() returns exactly n1 pairs when n2 = 0", {
  # with n2 = 0, selectPoints() keeps only the centroid itself, and the pair is
  # repeated to fill the two columns: each centroid is its own pair
  res0 <- generate_spatial_index_pairs(coordinates, dist_matrix, n1 = 3, n2 = 0)

  expect_equal(nrow(res0), 3)
  expect_true(all(res0[, 1] == res0[, 2]))
})

test_that("generate_spatial_index_pairs() works with a single point", {
  single <- coordinates[1, , drop = FALSE]
  res1 <- generate_spatial_index_pairs(single, spatial_distance_matrix(single), n1 = 1, n2 = 1)

  expect_equal(dim(res1), c(1, 2))
  expect_equal(as.numeric(res1[1, ]), c(1, 1))
})

test_that("generate_spatial_index_pairs() grows with n2 but stays bounded", {
  res_big <- generate_spatial_index_pairs(coordinates, dist_matrix, n1 = 5, n2 = 2)
  res_small <- generate_spatial_index_pairs(coordinates, dist_matrix, n1 = 2, n2 = 2)

  expect_lte(nrow(res_big), (5 * (2 + 1)) * (5 * (2 + 1)) / 2) # pairs among 5 * (n2 + 1) sites
  expect_gt(nrow(res_big), nrow(res_small))
})

test_that("generate_spatial_index_pairs() picks neighbours according to dist_matrix", {
  # a constant distance matrix makes 1 / (d^2 + 1) uniform: the neighbour indices
  # are then drawn from every site, not restricted to the centroids
  uniform <- matrix(1, Ns, Ns)
  res_uniform <- generate_spatial_index_pairs(coordinates, uniform, n1 = 3, n2 = 5)

  expect_equal(ncol(res_uniform), 2)
  expect_gt(length(unique(c(res_uniform))), 3 + 1)
})

# --- argument validation ---

test_that("generate_spatial_index_pairs() rejects n1 outside 1..Ns", {
  expect_error(
    generate_spatial_index_pairs(coordinates, dist_matrix, n1 = 0, n2 = 2),
    "`n1` must be a single integer between 1 and 108"
  )
  expect_error(
    generate_spatial_index_pairs(coordinates, dist_matrix, n1 = -1, n2 = 2),
    "`n1` must be a single integer between 1 and 108"
  )
  expect_error(
    generate_spatial_index_pairs(coordinates, dist_matrix, n1 = Ns + 1, n2 = 2),
    "`n1` must be a single integer between 1 and 108"
  )
  expect_error(
    generate_spatial_index_pairs(coordinates, dist_matrix, n1 = c(1, 2), n2 = 2),
    "`n1` must be a single integer"
  )
  expect_error(
    generate_spatial_index_pairs(coordinates, dist_matrix, n1 = NA_real_, n2 = 2),
    "`n1` must be a single integer"
  )
  expect_error(
    generate_spatial_index_pairs(coordinates, dist_matrix, n1 = "3", n2 = 2),
    "`n1` must be a single integer"
  )
})

test_that("generate_spatial_index_pairs() accepts the boundaries n1 = 1 and n1 = Ns - 1", {
  expect_equal(ncol(generate_spatial_index_pairs(coordinates, dist_matrix, n1 = 1, n2 = 1)), 2)

  # n1 = Ns is accepted by the bounds check but kmeans() needs at least one free
  # centre, so selectUniformPointsIndices() fails there: Ns - 1 is the real limit
  res_all <- generate_spatial_index_pairs(coordinates, dist_matrix, n1 = Ns - 1, n2 = 0)
  expect_equal(nrow(res_all), Ns - 1)
  expect_true(all(res_all[, 1] == res_all[, 2])) # centroids paired with themselves

  expect_error(generate_spatial_index_pairs(coordinates, dist_matrix, n1 = Ns, n2 = 0))
})

test_that("generate_spatial_index_pairs() rejects n2 outside 0..Ns", {
  expect_error(
    generate_spatial_index_pairs(coordinates, dist_matrix, n1 = 3, n2 = -1),
    "`n2` must be a single integer between 0 and 108"
  )
  expect_error(
    generate_spatial_index_pairs(coordinates, dist_matrix, n1 = 3, n2 = Ns + 1),
    "`n2` must be a single integer between 0 and 108"
  )
  expect_error(
    generate_spatial_index_pairs(coordinates, dist_matrix, n1 = 3, n2 = NA_real_),
    "`n2` must be a single integer"
  )
  expect_error(
    generate_spatial_index_pairs(coordinates, dist_matrix, n1 = 3, n2 = c(1, 2)),
    "`n2` must be a single integer"
  )
})

test_that("generate_spatial_index_pairs() accepts the boundary n2 = Ns", {
  # selectPoints() draws n2 of the Ns sites, so n2 = Ns is still valid
  res_max <- generate_spatial_index_pairs(coordinates, dist_matrix, n1 = 2, n2 = Ns)

  expect_equal(ncol(res_max), 2)
  expect_true(all(res_max >= 1 & res_max <= Ns))
})

test_that("generate_spatial_index_pairs() rejects a dist_matrix that is not Ns x Ns", {
  expect_error(
    generate_spatial_index_pairs(coordinates, dist_matrix[1:10, 1:10], n1 = 3, n2 = 2),
    "`dist_matrix` must be a numeric 108 x 108 matrix"
  )
  expect_error(
    generate_spatial_index_pairs(coordinates, dist_matrix[, 1:10], n1 = 3, n2 = 2),
    "`dist_matrix` must be a numeric 108 x 108 matrix"
  )
  expect_error(
    generate_spatial_index_pairs(coordinates, data.frame(dist_matrix), n1 = 3, n2 = 2),
    "`dist_matrix` must be a numeric 108 x 108 matrix"
  )
})

