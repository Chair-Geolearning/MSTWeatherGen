# Matern covariance kernel used by Gneiting():
#   C_M(h; r, v) = 2^(1-v) / Gamma(v) * (r h)^v * K_v(r h),   C_M(0; r, v) = 1

test_that("Matern() is normalised to 1 at zero distance, whatever r and v", {
  for (v in c(0.25, 0.5, 1, 2.5)) {
    expect_equal(Matern(0, r = 1, v = v), 1)
  }
  expect_equal(Matern(c(0, 0, 0), r = 1.7, v = 0.5), c(1, 1, 1))
  expect_equal(Matern(c(0, 0, 1), r = 1, v = 1), c(1, 1, Matern(1, 1, 1)))
})

test_that("Matern() matches its closed form for v = 0.5 (exponential), v = 1.5 and v = 2.5", {
  h <- c(0.1, 0.5, 1, 2)
  r <- 1

  # v = 1/2: exp(-r h)
  expect_equal(Matern(h, r, v = 0.5), exp(-r * h), tolerance = 1e-12)
  # v = 3/2: (1 + r h) exp(-r h)
  expect_equal(Matern(h, r, v = 1.5), (1 + r * h) * exp(-r * h), tolerance = 1e-12)
  # v = 5/2: (1 + r h + (r h)^2 / 3) exp(-r h)
  expect_equal(Matern(h, r, v = 2.5), (1 + r * h + (r * h)^2 / 3) * exp(-r * h), tolerance = 1e-12)
})

test_that("Matern() only depends on |h|", {
  h <- c(0.5, 1, 2)
  expect_equal(Matern(h, r = 2, v = 1), Matern(-h, r = 2, v = 1))
})

test_that("Matern() decreases with h and stays in [0, 1]", {
  h <- seq(0, 5, length.out = 50)

  for (v in c(0.25, 0.5, 1, 3)) {
    res <- Matern(h, r = 1, v = v)
    expect_true(all(diff(res) <= 0))
    expect_true(all(res >= 0 & res <= 1))
    expect_true(all(is.finite(res)))
  }
})

test_that("Matern() tends to 0 for a large distance", {
  expect_lt(Matern(1e6, r = 1, v = 1), 1e-6)
})

test_that("Matern() returns a vector as long as h", {
  h <- c(0, 0.5, 1, 2)
  expect_length(Matern(h, r = 1, v = 0.5), length(h))
})

test_that("Matern() accepts a non-integer smoothness", {
  expect_true(all(is.finite(Matern(c(0.2, 0.7, 1.5), r = 1.2, v = 0.3))))
})

test_that("Matern() with r = 0 and h = 0 is 1, and undefined (NaN) elsewhere", {
  # r = 0 is outside the admissible range (r > 0, see parameters.R): r h = 0 for
  # every h, and K_v(0) is infinite. Only h = 0 is caught by the truncation.
  expect_equal(Matern(0, r = 0, v = 1), 1)
  expect_true(all(is.nan(Matern(c(0.5, 1, 2), r = 0, v = 1))))
})
