# Libraries:
library(testthat)

# Data:
data("data", package = "MSTWeatherGen")
data("coordinates", package = "MSTWeatherGen")
names <- c("Precipitation", "Wind", "Temp_max")
dates <- seq(as.Date("2018-01-01"), as.Date("2021-12-31"), by = "day")

# Parameters:
# par_all is rebuilt from initialize_par_all() so it follows the current
# parameter naming (the saved par_all.rds fixture predates the a1/Bi/... rename).
par_s_mat <- do.call(cbind, par_s)
par_all <- initialize_par_all(
  names = names,
  par_s = par_s_mat,
  rho1 = initialize_rho1(ax_file, names),
  cr = cr
)

Vi <- Vi
uh <- uh
cr <- cr

# All model parameters are optimized by loglik(); passing the full vector keeps
# the test independent of which parameters are currently optimized in each stage.
parms <- names(par_all)
par <- par_all[parms]

# loglik() no longer takes an `ep` argument: the variable pairs it needs are
# taken from `Vi`, which has the same v1/v2 layout that `ep` used to provide.
result <- loglik(
  par = par, parms = parms, par_all = par_all,
  data = data, names = names, Vi = Vi,
  h = NULL, u = NULL, uh = uh, cr = cr
)

# 0.
test_that("le résultat est un scalaire numérique fini", {
  expect_length(result, 1)
  expect_true(is.numeric(result))
  expect_true(is.finite(result))
})

# 1.
test_that("le résultat n'est pas NA ou NaN", {
  expect_false(is.na(result))
  expect_false(is.nan(result))
})

# 2.
test_that("deux appels identiques donnent le même résultat", {
  result1 <- loglik(
    par = par, parms = parms, par_all = par_all,
    data = data, names = names, Vi = Vi,
    h = NULL, u = NULL, uh = uh, cr = cr
  )
  expect_equal(result, result1)
})

# 3.
test_that("changer les paramètres change le résultat", {
  result1 <- loglik(
    par = par * 0.9, parms = parms, par_all = par_all,
    data = data, names = names, Vi = Vi,
    h = NULL, u = NULL, uh = uh, cr = cr
  )
  expect_false(isTRUE(all.equal(result, result1)))
})
