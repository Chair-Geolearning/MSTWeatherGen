# Libraries:
library(testthat)

# Data:
data("data", package = "MSTWeatherGen")
data("coordinates", package = "MSTWeatherGen")
names <- c("Precipitation", "Wind", "Temp_max")
dates <- seq(as.Date("2018-01-01"), as.Date("2021-12-31"), by = "day")

# Both optimizers now have the signature (par_all, data, names, Vi, uh, cr, max_it):
# the `ep` argument was removed (it duplicated Vi, commit 043a48f). loglik() has
# the same signature, with h and u optional.
#
# The inputs below are rebuilt from the fixtures of setup.R, which still carry
# the pre-refactoring names (a1/d1/g1, Ai/Bi/Ci, ...). They are converted here
# to the current schema (R/parameters.R) so that the optimizers can run.
ep_current <- c(
  "a", "b", "c", "d", "e",
  paste(names, "Ai", sep = ":"),
  paste0(names, "-", names, ":aii"),
  paste0(names, "-", names, ":nuii"),
  paste0(ep$v1, "-", ep$v2, ":rho1ij"),
  paste0(names, ":r2ii"),
  paste0(names, ":r1ii")
)

# a, d, e share the old "a1" value, c the old "g1", the decays the old "Bi"
# (1/range in time), and rho1ij the old "Ci" (the pointwise correlation).
par_current <- setNames(rep(0.1, length(ep_current)), ep_current)
par_current[c("a", "d", "e")] <- unname(par_all["a1"])
par_current["c"] <- unname(par_all["g1"])
par_current[paste0(names, ":r1ii")] <- unname(par_all[paste(names, "Bi", sep = ":")])
par_current[paste0(names, "-", names, ":aii")] <- unname(par_all[paste(paste(names, names, sep = "-"), "aii", sep = ":")])
par_current[paste0(names, "-", names, ":nuii")] <- unname(par_all[paste(paste(names, names, sep = "-"), "nuii", sep = ":")])
par_current[grepl(":rho1ij$", names(par_current))] <-
  unname(par_all[paste(paste(ep$v1, ep$v2, sep = "-"), "beta1ij", sep = ":")])
par_current["Precipitation-Precipitation:rho1ij"] <- unname(par_all["Precipitation:Ci"])
par_current["Wind-Wind:rho1ij"] <- unname(par_all["Wind:Ci"])
par_current["Temp_max-Temp_max:rho1ij"] <- unname(par_all["Temp_max:Ci"])
par_current[ep_current] <- par_current[ep_current] * 0 + par_current[ep_current] # keep names

uh_lag0 <- uh[uh[, 1] == 0, ]
max_it <- 10

run_spatial <- function() {
  suppressMessages(suppressWarnings(
    optimize_spatial_parameters(par_current, data, names, Vi, uh_lag0, cr, max_it)
  ))
}

# --- optimize_spatial_parameters() ---

test_that("optimize_spatial_parameters() returns a complete par_all vector", {
  res <- run_spatial()

  expect_type(res, "double")
  # same keys, in the order of parameters.R (a, b, c, d, e, Ai, aii, nuii, rho1ij, r2ii, r1ii)
  expect_equal(names(res), ep_current)
})

test_that("optimize_spatial_parameters() only moves the aii parameters", {
  res <- run_spatial()
  aii <- paste0(names, "-", names, ":aii")

  others <- setdiff(ep_current, aii)
  expect_equal(unname(res[others]), unname(par_current[others]))
})

test_that("optimize_spatial_parameters() is deterministic", {
  # loglik() starts with parallel::mclapply() over the same fixed inputs
  expect_identical(run_spatial(), run_spatial())
})

# --- optimize_temporal_parameters() ---

test_that("optimize_temporal_parameters() returns a complete par_all vector", {
  res <- suppressMessages(suppressWarnings(
    optimize_temporal_parameters(par_current, data, names, Vi, uh_lag0, cr, max_it)
  ))

  expect_type(res, "double")
  expect_equal(names(res), ep_current)
})

# --- loglik() ---

test_that("loglik() returns a finite negative log-likelihood", {
  res <- suppressMessages(suppressWarnings(
    loglik(par = par_current, parms = names(par_current), par_all = par_current,
           data = data, names = names, Vi = Vi, uh = uh_lag0, cr = cr)
  ))

  expect_length(res, 1)
  expect_type(res, "double")
  expect_true(is.finite(res))
})

test_that("loglik() is deterministic and sensitive to its parameters", {
  ll <- function(p) {
    suppressMessages(suppressWarnings(
      loglik(par = p, parms = names(p), par_all = par_current,
             data = data, names = names, Vi = Vi, uh = uh_lag0, cr = cr)
    ))
  }
  base <- ll(par_current)

  expect_equal(ll(par_current), base)
  expect_false(isTRUE(all.equal(ll(par_current * 0.9), base)))
})
