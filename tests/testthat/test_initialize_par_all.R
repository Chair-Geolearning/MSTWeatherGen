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
  rho1 = rho1_init
)


#--------Tests--------

# 0.
test_that("initialize_par_all runs without error", {
  # silent: rho2 is not checked here (it is recomputed by compute_rho2()
  # from the current parameters wherever it is needed)
  expect_silent({
    par_all <- initialize_par_all(
      names = names,
      par_s = par_s,
      rho1 = rho1_init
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
    rho1 = rho1_init
  )

  expect_identical(par_all_bis, par_all_TEST)
})

# 3.
test_that("default values are correctly assigned", {
  # rho2ij is not carried by par_all: it is recomputed by compute_rho2()
  # wherever it is needed. Self-pairs are set to 1 and cross-pairs keep the
  # generic placeholder 0.1; these values are NOT validated against cr.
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
    initialize_par_all(names = names, par_s = par_s, rho1 = ax),
    "rho1 is not a matrix"
  )
})

# 8. Univariate case: no cross-pair, no bogus "NA:rho1ij" entry.
test_that("univariate input gives no cross-pair parameter", {
  nm <- "Precip"
  ps1 <- matrix(c(0.5, 1), nrow = 2, dimnames = list(NULL, nm))
  r1 <- matrix(1, 1, 1, dimnames = list(nm, nm))
  par_all_u <- initialize_par_all(nm, ps1, r1)

  expect_false(anyNA(names(par_all_u)))
  expect_false(any(grepl("NA", names(par_all_u))))
  expect_equal(length(par_all_u), 12L)
  expect_equal(unname(par_all_u["Precip-Precip:aii"]), 0.5)
  expect_equal(unname(par_all_u["Precip-Precip:nuii"]), 1)
  expect_equal(unname(par_all_u["Precip-Precip:rho1ij"]), 1)
})

# 9. Bivariate case: exactly one cross-pair.
test_that("bivariate input has one cross-pair", {
  nm <- c("A", "B")
  ps2 <- matrix(c(1, 1, 1, 1), nrow = 2, dimnames = list(NULL, nm))
  r2 <- matrix(c(1, 0.4, 0.4, 1), 2, 2, dimnames = list(nm, nm))
  par_all_b <- initialize_par_all(nm, ps2, r2)

  expect_equal(sum(grepl("A-B", names(par_all_b))), 2L) # rho1ij and rho2ij
  expect_equal(unname(par_all_b["A-B:rho1ij"]), 0.4)
  expect_equal(unname(par_all_b["A-B:rho2ij"]), 0.1)   # placeholder
})

# 10. rho1 is made positive definite before being stored.
test_that("a non positive definite rho1 is repaired by nearPD", {
  nm <- c("A", "B")
  ps2 <- matrix(c(1, 1, 1, 1), nrow = 2, dimnames = list(NULL, nm))
  r_bad <- matrix(c(1, 1.5, 1.5, 1), 2, 2, dimnames = list(nm, nm))
  d <- diag(2)
  dimnames(d) <- list(nm, nm)
  par_all_r <- initialize_par_all(nm, ps2, r_bad)
  rho1 <- extract_rho1(create_df_param(par_all_r, nm), nm)

  # nearPD() repairs rho1, symmetric and with a positive spectrum. Caution: it
  # is only positive *semi*-definite (eigenvalue 1e-8 < .numeric_tolerance), so
  # is_positive_definite() is FALSE, and without corr = TRUE the diagonal is no
  # longer exactly 1. That is the behaviour of update_rho1_parameters(), pinned
  # here rather than asserted as a desirable property.
  expect_equal(rho1, t(rho1))
  expect_true(all(eigen(rho1, symmetric = TRUE)$values > 0))
  expect_equal(diag(rho1), c(A = 1, B = 1), tolerance = 1e-6)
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
