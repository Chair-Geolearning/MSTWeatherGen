library(testthat)

# Data
data("data", package = "MSTWeatherGen")
data("coordinates", package = "MSTWeatherGen")
names <- c("Precipitation", "Wind", "Temp_max")

# Parameters
par_s <- do.call(cbind, par_s)
rho1_init <- initialize_rho1(ax_file, names)
parm <- create_df_param(initialize_par_all(names, par_s, rho1_init, cr), names)


cr <- sapply(names, function(v1) {
  sapply(names, function(v2) {
    mean(sapply(1:dim(data)[2], function(j) cor(data[, j, v1], data[, j, v2], use = "complete.obs")), na.rm = TRUE)
  })
})

# 0.
test_that("compute_rho2 returns a symmetric matrix", {
  result <- compute_rho2(parm, names, cr)

  expect_true(is.matrix(result))
  expect_equal(nrow(result), ncol(result))
  expect_equal(result, t(result))
})

# 1.
test_that("compute_rho2 dimensions", {
  result <- compute_rho2(parm, names, cr)

  expect_equal(nrow(result), length(names))
  expect_equal(ncol(result), length(names))
})

# 2.
test_that("compute_rho2 names", {
  result <- compute_rho2(parm, names, cr)

  expect_equal(rownames(result), names)
  expect_equal(colnames(result), names)
})

# 3.
test_that("compute_rho2 retourne des valeurs numériques", {
  result <- compute_rho2(parm, names, cr)

  expect_true(all(is.numeric(result)))
  expect_true(all(is.finite(result)))
})
