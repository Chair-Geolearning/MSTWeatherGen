# Libraries:
library(testthat)

# Data:
data("data", package = "MSTWeatherGen")
data("coordinates", package = "MSTWeatherGen")
names <- c("Precipitation", "Wind", "Temp_max")
dates <- seq(as.Date("2018-01-01"), as.Date("2021-12-31"), by = "day")

# Dimensions
Nt <- dim(data)[1]
Ns <- dim(data)[2]
Nv <- dim(data)[3]

# Parameters
ax <- ax_file
par_s <- do.call(cbind, par_s)
ep <- generate_variable_index_pairs(names)
pairs <- paste(ep[, 1], ep[, 2], sep = "-")
self_pairs <- pairs[1:length(names)]
cross_pairs <- pairs[(length(names) + 1):length(pairs)]

rho1_init <- initialize_rho1(ax, names)

par_all_TEST <- initialize_par_all(
  names = names,
  par_s = par_s,
  rho1 = rho1_init,
  cr = cr
)


#--------Tests--------

# 0.
test_that("initialize_par_all runs without error", {
  expect_silent({
    par_all <- initialize_par_all(
      names = names,
      par_s = par_s,
      rho1 = rho1_init,
      cr = cr
    )
  })

  expect_type(par_all, "double")
  expect_false(anyNA(par_all))
  expect_true(length(par_all) > 0)
  expect_true(all(is.finite(par_all)))
})

# 1.
test_that("initialize_par_all creates expected parameter names", {
  expected_names <- c(
    paste(pairs, "rho2ij", sep = ":"),
    "a", "b", "c", "d", "e",
    paste(names, "Ai", sep = ":"),
    paste(self_pairs, "aii", sep = ":"),
    paste(self_pairs, "nuii", sep = ":"),
    paste(pairs, "rho1ij", sep = ":"),
    paste(names, "r2ii", sep = ":"),
    paste(names, "r1ii", sep = ":")
  )

  expect_setequal(names(par_all_TEST), expected_names)
  expect_equal(anyDuplicated(names(par_all_TEST)), 0L)
})

# 2.
test_that("initialize_par_all is deterministic", {
  par_all_bis <- initialize_par_all(
    names = names,
    par_s = par_s,
    rho1 = rho1_init,
    cr = cr
  )

  expect_identical(par_all_bis, par_all_TEST)
})

# 3.
test_that("default values are correctly assigned", {
  # self-pairs rho2ij are set to 1; cross-pairs keep the generic default 0.1
  # (they are computed by compute_rho2 during estimation)
  expect_equal(
    unname(par_all_TEST[paste(self_pairs, "rho2ij", sep = ":")]),
    rep(1, length(self_pairs))
  )
  expect_equal(
    unname(par_all_TEST[paste(cross_pairs, "rho2ij", sep = ":")]),
    rep(0.1, length(cross_pairs))
  )

  expect_equal(unname(par_all_TEST[c("a", "b", "c", "d", "e")]), unname(.init[c(.a, .b, .c, .d, .e)]))
  expect_equal(unname(par_all_TEST[paste(names, "Ai", sep = ":")]), rep(.init[.Ai], length(names)))
  expect_equal(unname(par_all_TEST[paste(names, "r2ii", sep = ":")]), rep(.init[.r2ii], length(names)))
  expect_equal(unname(par_all_TEST[paste(names, "r1ii", sep = ":")]), rep(.init[.r1ii], length(names)))
})

# 4.
test_that("par_s values are correctly assigned to aii and nuii", {
  aii_params <- paste(self_pairs, "aii", sep = ":")
  nuii_params <- paste(self_pairs, "nuii", sep = ":")

  expect_equal(unname(par_all_TEST[aii_params]), unname(par_s[1, ]))
  expect_equal(unname(par_all_TEST[nuii_params]), unname(par_s[2, ]))
})

# 5.
test_that("rho1 parameters match the rho1 matrix", {
  rho1_params <- paste(pairs, "rho1ij", sep = ":")

  expect_true(all(rho1_params %in% names(par_all_TEST)))
  expect_type(par_all_TEST[rho1_params], "double")

  # rho1_init is already nearPD-ed and named, so it is symmetric
  expected <- vapply(seq_along(pairs), function(i) {
    p <- strsplit(pairs[i], "-", fixed = TRUE)[[1]]
    rho1_init[p[1], p[2]]
  }, numeric(1))
  expect_equal(unname(par_all_TEST[rho1_params]), expected)
})

# 6.
test_that("initialize_par_all rejects a rho1 that is not a matrix", {
  expect_error(
    initialize_par_all(names = names, par_s = par_s, rho1 = ax, cr = cr),
    "rho1 is not a matrix"
  )
})

# 7.
test_that("par_all has expected length", {
  n_pairs <- length(pairs)
  n_names <- length(names)

  # rho2ij + rho1ij over all pairs, aii + nuii over self-pairs,
  # a..e, and Ai + r2ii + r1ii over names
  expected_length <- n_pairs * 2 + n_names * 2 + 5 + n_names * 3
  expect_equal(length(par_all_TEST), expected_length)
})
