# Libraries:
library(testthat)

# Minimal fixture: a small synthetic data set (3 locations, 1 variable, few
# observations per weather type) so the tests below are fast. The heavy test on
# the real data set is only run when R_TEST_ALL is set (see last block).

# ----- Fixture -----

make_fixture <- function(n_t = 40, ns = 3, seed = 42) {
  set.seed(seed)
  d <- array(rnorm(n_t * ns), dim = c(n_t, ns, 1))
  dimnames(d) <- list(NULL, NULL, "Precipitation")
  d[1:5, 1, 1] <- 0 # some zeros, as for precipitation
  coordinates <- data.frame(x = c(0, 1, 5)[seq_len(ns)], y = rep(0, ns))
  list(data = d, coordinates = coordinates, names = "Precipitation",
       wt = rep(c(1, 2), each = n_t / 2))
}

fx <- make_fixture()

lmbd <- estimate_lambda_transformations(
  data        = fx$data,
  wt          = fx$wt,
  names       = fx$names,
  coordinates = fx$coordinates
)$lambda_transformations

transform_fx <- function(lmbd_par = lmbd, dat = fx$data, wtype = fx$wt) {
  transformations(
    data        = dat,
    wt          = wtype,
    names       = fx$names,
    coordinates = fx$coordinates,
    lmbd        = lmbd_par
  )
}

# ----- Testing -----

# 0.
test_that("transformations returns an array with the same dimensions as input", {
  res <- transform_fx()
  expect_true(is.array(res))
  expect_equal(dim(res), dim(fx$data))
  expect_equal(dimnames(res), dimnames(fx$data))
})

# 1. Only non-zero values are transformed; zeros are kept as-is.
test_that("transformations leaves zeros untouched", {
  res <- transform_fx()
  expect_true(all(res[fx$data == 0] == 0))
})

# 2.
test_that("transformed values are finite", {
  expect_true(all(is.finite(transform_fx())))
})

# 3.
test_that("transformations changes values", {
  expect_false(identical(fx$data, transform_fx()))
})

# 4. Fallback: an NA coef[2] at one location must not hang nor error.
test_that("transformations falls back to nearest valid station when coef[2] is NA", {
  lmbd_mod <- lmbd
  lmbd_mod[[1]][[1]][[2]]$fit$coef[2] <- NA

  res_mod <- transform_fx(lmbd_par = lmbd_mod)

  expect_true(is.array(res_mod))
  expect_equal(dim(res_mod), dim(fx$data))
  expect_true(all(is.finite(res_mod[res_mod != 0])))
})

# 5. Fallback must use the *closest* valid location.
test_that("transformations picks the closest valid station", {
  # expected output: reference result, except station 2 (wt == 1, non-zero
  # values) which must be transformed with station 1's whole transformation
  expected <- transform_fx() # reference: every station uses its own transform
  sel <- array(FALSE, dim(fx$data))
  sel[fx$wt == 1, 2, 1] <- TRUE
  t_idx <- arrayInd(which(sel), dim(fx$data))[, 1]
  expected[cbind(t_idx, 2, 1)] <- predict_orderNormTransf(
    lmbd[[1]][[1]][[1]], newdata = fx$data[cbind(t_idx, 2, 1)], inverse = FALSE
  )

  # stations are at (0, 0), (1, 0), (5, 0): station 2 is closest to station 1
  lmbd_mod <- lmbd
  lmbd_mod[[1]][[1]][[2]]$fit$coef[2] <- NA
  expect_equal(transform_fx(lmbd_par = lmbd_mod), expected)
})

# 6. [BUG CONNU, corrigé] all stations have coef[2] = NA: no infinite loop,
#    the data is left untransformed.
test_that("transformations does not hang when all stations have coef[2] NA", {
  lmbd_mod <- lmbd
  for (jj in seq_along(lmbd_mod[[1]][[1]])) {
    lmbd_mod[[1]][[1]][[jj]]$fit$coef[2] <- NA
  }

  res_mod <- transform_fx(lmbd_par = lmbd_mod)
  # weather type 1 is left untransformed, weather type 2 uses its own lambdas
  expect_equal(res_mod[fx$wt == 1, , 1], fx$data[fx$wt == 1, , 1])
  expect_equal(res_mod[fx$wt == 2, , 1],
               transform_fx()[fx$wt == 2, , 1])
})

# 7.
test_that("transformations handles data with all-zero values without error", {
  data0 <- fx$data
  data0[] <- 0
  expect_equal(transform_fx(dat = data0), data0)
})

# 8.
test_that("transformations works with a single weather type", {
  wt1 <- rep(1, length(fx$wt))
  res1 <- transform_fx(wtype = wt1)
  expect_true(is.array(res1))
  expect_equal(dim(res1), dim(fx$data))
})

# ----- Heavy test on the shipped data set (opt-in) -----

test_that("[heavy] transformations on the shipped data set", {
  skip_if(!isTRUE(as.logical(Sys.getenv("R_TEST_ALL"))),
          "set R_TEST_ALL=TRUE to run the heavy tests")

  data("data", package = "MSTWeatherGen")
  data("coordinates", package = "MSTWeatherGen")
  names <- c("Precipitation", "Wind", "Temp_max")

  set.seed(1)
  wt <- resultperm$cluster

  lmbd_real <- estimate_lambda_transformations(
    data        = data,
    wt          = wt,
    names       = names,
    coordinates = coordinates
  )$lambda_transformations

  res <- transformations(
    data        = data,
    wt          = wt,
    names       = names,
    coordinates = coordinates,
    lmbd        = lmbd_real
  )

  expect_equal(dim(res), dim(data))
  expect_true(all(is.finite(res)))
  expect_false(identical(data, res))
})
