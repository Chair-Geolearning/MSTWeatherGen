library(testthat)

# Data
data("data", package = "MSTWeatherGen")
data("coordinates", package = "MSTWeatherGen")
names <- c("Precipitation", "Wind", "Temp_max")
ep <- generate_variable_index_pairs(names)

# Parameters
# par_all is built from initialize_par_all() rather than from a saved fixture,
# so it always follows the current parameter naming scheme.
par_s_mat <- do.call(cbind, par_s)
par_all_TEST <- initialize_par_all(
  names = names,
  par_s = par_s_mat,
  rho1 = initialize_rho1(ax_file, names),
  cr = cr
)

# ------------ TESTS --------------

# 0.
test_that("param return a df", {
  parm <- create_df_param(par_all_TEST, names)

  expect_true(is.data.frame(parm))
})

# 1.
test_that("col and row number", {
  parm <- create_df_param(par_all_TEST, names)

  expect_equal(nrow(parm), nrow(ep))
})

# 2.
test_that("the result contain v1 and v2", {
  parm <- create_df_param(par_all_TEST, names)

  expect_true("v1" %in% colnames(parm))
  expect_true("v2" %in% colnames(parm))
  expect_equal(parm$v1, ep$v1)
  expect_equal(parm$v2, ep$v2)
})

# 3.
test_that("it contains the right parameters.", {
  parm <- create_df_param(par_all_TEST, names)

  required_cols <- c(
    "v1", "v2",
    # Gneiting pseudo-variogram, shared by all pairs
    "a", "b", "c", "d", "e",
    # per-variable parameters, expanded as (i, j) columns
    "Ai", "Aj", "aii", "ajj", "nuii", "nujj",
    "r1ii", "r1jj", "r2ii", "r2jj",
    # per-pair correlations
    "rho1ij", "rho2ij"
  )

  expect_true(all(required_cols %in% colnames(parm)))
})

# 4.
test_that("no parameter column is missing from par_all", {
  parm <- create_df_param(par_all_TEST, names)

  parameter_cols <- setdiff(colnames(parm), c("v1", "v2"))
  expect_false(anyNA(parm[parameter_cols]))
})

# 5.
test_that("values are taken from par_all", {
  parm <- create_df_param(par_all_TEST, names)

  expect_equal(unique(parm$a), unname(par_all_TEST["a"]))
  expect_equal(parm$Ai, unname(par_all_TEST[paste(parm$v1, "Ai", sep = ":")]))
  expect_equal(parm$r1jj, unname(par_all_TEST[paste(parm$v2, "r1ii", sep = ":")]))
  expect_equal(
    parm$rho1ij,
    unname(par_all_TEST[paste0(parm$v1, "-", parm$v2, ":rho1ij")])
  )
})
