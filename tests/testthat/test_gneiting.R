# Covariance between variables i and j at spatial lag h and temporal lag u:
#   Gneiting(h, u, par)                          = C2 alone (equation 8)
#   full_spatio_temporal_cov(h, u, par, rho2ij)  = beta1 * exp(-r1ij|u|)
#                                                  + rho2ij * w2 * exp(-r2ij|u|) * Gneiting(h, u, par)
# with  beta1 = rho1ij * w1,  w1 = sqrt(r1ii r1jj) / r1ij,  r1ij = sqrt((r1ii^2 + r1jj^2) / 2)
# and   w2 = sqrt(r2ii r2jj) / r2ij,  r2ij = sqrt((r2ii^2 + r2jj^2) / 2)
# Parameter positions are the ones of R/parameters.R (.a ... .rho2ij).
# Everything below is written with plain doubles, not the package constants, so that
# the expected values can be checked by hand.

# Non-symmetric pair parameters, all distinct, so that a mix-up between two
# parameter positions shows up in the expected values.
par_pair <- c(
  a      = 0.7, # .a
  b      = 0.5, # .b
  c      = 0.9, # .c
  d      = 0.4, # .d
  e      = 0.6, # .e
  Ai     = 0.3, # .Ai
  Aj     = 0.5, # .Aj
  aii    = 1.5, # .aii
  ajj    = 2,   # .ajj
  nuii   = 0.8, # .nuii
  nujj   = 1.2, # .nujj
  rho1ij = 0.6, # .rho1ij
  r2ii   = 0.8, # .r2ii
  r2jj   = 1.1, # .r2jj
  r1ii   = 1.3, # .r1ii
  r1jj   = 2.2, # .r1jj
  rho2ij = 1    # .rho2ij (not read by Gneiting())
)

# Temporal part of the covariance, C1 (equation 7)
temporal_part <- function(p, u) {
  r1ij <- sqrt((p[["r1ii"]]^2 + p[["r1jj"]]^2) / 2)
  beta1 <- p[["rho1ij"]] * sqrt(p[["r1ii"]] * p[["r1jj"]]) / r1ij
  beta1 * exp(-r1ij * abs(u))
}

# Reference implementation of equations 6-8, written independently of the package
expected_cov <- function(h, u, p, rho2ij) {
  aij <- sqrt((p[["aii"]]^2 + p[["ajj"]]^2) / 2)
  nuij <- (p[["nuii"]] + p[["nujj"]]) / 2
  eta <- ((p[["a"]] * abs(u))^(2 * p[["b"]]) + 1)^p[["c"]] -
    p[["Ai"]] * p[["Aj"]] * ((p[["d"]] * abs(u))^(2 * p[["e"]]) + 1)^(-p[["c"]])
  cross_factor <- (p[["aii"]]^p[["nuii"]] * p[["ajj"]]^p[["nujj"]]) / aij^(2 * nuij) *
    gamma(nuij) / (sqrt(gamma(p[["nuii"]])) * sqrt(gamma(p[["nujj"]]))) *
    sqrt((1 - p[["Ai"]]^2) * (1 - p[["Aj"]]^2))
  r2ij <- sqrt((p[["r2ii"]]^2 + p[["r2jj"]]^2) / 2)
  w2 <- sqrt(p[["r2ii"]] * p[["r2jj"]]) / r2ij

  temporal_part(p, u) +
    rho2ij * w2 * exp(-r2ij * abs(u)) * cross_factor / eta *
      Matern(abs(h), sqrt(aij^2 / eta), nuij)
}

# ---------------------------------------------------------------------------
# Gneiting(): the purely spatio-temporal component C2
# ---------------------------------------------------------------------------

test_that("Gneiting() matches equation 8, step by step, at the point (h = 0.8, u = 1.5)", {
  aij <- sqrt((1.5^2 + 2^2) / 2)
  nuij <- (0.8 + 1.2) / 2
  eta <- ((0.7 * 1.5)^(2 * 0.5) + 1)^0.9 - 0.3 * 0.5 * ((0.4 * 1.5)^(2 * 0.6) + 1)^(-0.9)
  cf <- (1.5^0.8 * 2^1.2) / aij^(2 * nuij) * gamma(nuij) /
    (sqrt(gamma(0.8)) * sqrt(gamma(1.2))) * sqrt((1 - 0.3^2) * (1 - 0.5^2))
  hand <- cf / eta * Matern(0.8, sqrt(aij^2 / eta), nuij)

  expect_equal(unname(Gneiting(0.8, 1.5, par_pair)), hand)
})

test_that("Gneiting() at (0, 0) is finite and equal to its limit, cross_factor / eta(0)", {
  # eta(0) = 1 - Ai * Aj = 0.85 ; Matern(0) = 1. This is the only place where the
  # Matern truncation is used, and it used to be asserted as a NaN.
  eta0 <- 1 - 0.3 * 0.5
  aij <- sqrt((1.5^2 + 2^2) / 2)
  cf <- (1.5^0.8 * 2^1.2) / aij^2 * gamma(1) /
    (sqrt(gamma(0.8)) * sqrt(gamma(1.2))) * sqrt((1 - 0.3^2) * (1 - 0.5^2))

  expect_true(is.finite(Gneiting(0, 0, par_pair)))
  expect_equal(unname(Gneiting(0, 0, par_pair)), cf / eta0)
})

test_that("Gneiting() decreases with the spatial lag and with the temporal lag", {
  h <- seq(0, 3, by = 0.25)
  u <- seq(0, 4, by = 0.5)

  expect_true(all(diff(Gneiting(h, u = 1, par_pair)) < 0))
  expect_true(all(diff(Gneiting(h = 0.5, u, par_pair)) < 0))
})

test_that("Gneiting() only depends on |u| (temporal stationarity)", {
  expect_equal(Gneiting(0.5, 1, par_pair), Gneiting(0.5, -1, par_pair))
  expect_equal(Gneiting(0.5, 2.5, par_pair), Gneiting(0.5, -2.5, par_pair))
})

test_that("Gneiting() only depends on |h| (spatial isotropy)", {
  expect_equal(Gneiting(-0.5, 1, par_pair), Gneiting(0.5, 1, par_pair))
})

test_that("Gneiting() recycles scalar and vector inputs", {
  h <- c(0, 0.5, 1)
  u <- c(0.5, 1, 2)

  expect_length(Gneiting(h, u = 0.5, par_pair), length(h))
  expect_length(Gneiting(h = 0.5, u, par_pair), length(u))
  expect_length(Gneiting(h, u, par_pair), 3)
  expect_true(all(is.finite(Gneiting(h, u, par_pair))))
})

test_that("Gneiting() gives the same values for a named or an unnamed parameter vector", {
  expect_equal(unname(Gneiting(0.5, 1, par_pair)), unname(Gneiting(0.5, 1, unname(par_pair))))
})

test_that("Gneiting() vanishes when the cross factor sqrt((1 - Ai^2)(1 - Aj^2)) is zero", {
  p_weights <- par_pair
  p_weights[["Ai"]] <- 1
  expect_equal(unname(Gneiting(c(0.5, 1), 1, p_weights)), c(0, 0))
  # Ai = Aj = 0 on the other hand keeps a cross factor of 1
  p_zero <- par_pair
  p_zero[["Ai"]] <- 0
  p_zero[["Aj"]] <- 0
  expect_gt(unname(Gneiting(0.5, 1, p_zero)), 0)
})

# ---------------------------------------------------------------------------
# full_spatio_temporal_cov(): C1 + C2
# ---------------------------------------------------------------------------

test_that("full_spatio_temporal_cov() equals the reference covariance on a grid", {
  h <- c(0, 0.5, 2)
  u <- c(0, 1, 3)

  expect_equal(
    unname(full_spatio_temporal_cov(h, u, par_pair, rho2ij = 0.7)),
    expected_cov(h, u, par_pair, rho2ij = 0.7)
  )
})

test_that("full_spatio_temporal_cov() at (h = 0, u = 0) is the sum of the two components", {
  beta1 <- temporal_part(par_pair, 0)
  r2ij <- sqrt((0.8^2 + 1.1^2) / 2)
  w2 <- sqrt(0.8 * 1.1) / r2ij

  expect_equal(
    unname(full_spatio_temporal_cov(0, 0, par_pair, rho2ij = 1)),
    beta1 + w2 * unname(Gneiting(0, 0, par_pair))
  )
})

test_that("full_spatio_temporal_cov() at lag (0, 0) is positive and above its temporal part", {
  res <- full_spatio_temporal_cov(0, 0, par_pair, rho2ij = 1)
  expect_gt(res, 0)
  expect_gt(res, temporal_part(par_pair, 0))
})

test_that("full_spatio_temporal_cov() decreases with the temporal lag", {
  u <- seq(0, 5, by = 0.5)
  expect_true(all(diff(full_spatio_temporal_cov(0, u, par_pair, rho2ij = 1)) < 0))
})

test_that("full_spatio_temporal_cov() with rho2ij = 0 is C1 alone, whatever h", {
  u <- c(0, 1, 2)

  expect_equal(unname(full_spatio_temporal_cov(0, u, par_pair, rho2ij = 0)), temporal_part(par_pair, u))
  expect_equal(
    unname(full_spatio_temporal_cov(0, u, par_pair, rho2ij = 0)),
    unname(full_spatio_temporal_cov(10, u, par_pair, rho2ij = 0))
  )
})

test_that("full_spatio_temporal_cov() is linear in rho2ij", {
  base <- unname(full_spatio_temporal_cov(0, 1, par_pair, rho2ij = 0))
  one <- unname(full_spatio_temporal_cov(0, 1, par_pair, rho2ij = 1))

  expect_equal(
    unname(full_spatio_temporal_cov(0, 1, par_pair, rho2ij = 0.5)),
    base + 0.5 * (one - base)
  )
})
