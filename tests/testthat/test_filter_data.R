# Libraries:
library(testthat)

# Data :
data("data", package = "MSTWeatherGen")
data("coordinates", package = "MSTWeatherGen")
names <- c("Precipitation", "Wind", "Temp_max")
dates <- seq(as.Date("2018-01-01"), as.Date("2021-12-31"), by = "day")
summer <- list(min_day = 1, max_day = 31, min_month = 6, max_month = 8)
seasons <- list(
  s1 = list(min_day = 1, max_day = 29, min_month = 12, max_month = 2),
  s2 = list(min_day = 1, max_day = 31, min_month = 3, max_month = 5),
  s3 = list(min_day = 1, max_day = 31, min_month = 6, max_month = 8),
  s4 = list(min_day = 1, max_day = 30, min_month = 9, max_month = 11)
)

# --- TESTS ---

# 0.
test_that("The argument types are correct", {
  expect_type(data, "double")
  expect_equal(class(dates), "Date")
  expect_type(summer, "list")
  expect_type(seasons, "list")
})

# 1.
test_that("filter_season_data returns the correct dimensions", {
  result <- filter_season_data(data, dates, summer, names = names)

  expect_equal(dim(result$data_filtered)[2], dim(data)[2]) # Spatial variables unchanged
  expect_equal(dim(result$data_filtered)[3], dim(data)[3]) # Meteorological variables unchanged
  expect_equal(length(result$dates_filtered), dim(result$data_filtered)[1]) # Date dimensions preserved
})

# 2.
test_that("Structure of the filtered data", {
  result <- filter_season_data(data, dates, summer)

  expect_type(result$data_filtered, "double")
  expect_equal(length(result$dates_filtered), dim(result$data_filtered)[1])
})

# 3.
test_that("Empty data", {
  empty_data <- array(NA, dim = c(0, 3, 3)) # Empty table
  season <- list(min_day = 1, max_day = 31, min_month = 1, max_month = 12)
  expect_error(result <- filter_season_data(empty_data, dates, season))
})
# Setup univarié
names_univ <- "Temp_max"

# 4.
test_that("filter_season_data univarié : data_filtered reste un tableau 3D", {
  result <- filter_season_data(data, dates, summer, names = names_univ)
  expect_equal(length(dim(result$data_filtered)), 3L)
})

# 5.
test_that("filter_season_data univarié : 3ème dimension vaut 1 avec le bon nom", {
  result <- filter_season_data(data, dates, summer, names = names_univ)
  expect_equal(dim(result$data_filtered)[3], 1L)
  expect_equal(dimnames(result$data_filtered)[[3]], names_univ)
})

# Setup bivarié
names_biv <- c("Wind", "Temp_max")

# 6.
test_that("filter_season_data bivarié : data_filtered reste un tableau 3D", {
  result <- filter_season_data(data, dates, summer, names = names_biv)
  expect_equal(length(dim(result$data_filtered)), 3L)
  expect_equal(dim(result$data_filtered)[3], 2L)
  expect_equal(dimnames(result$data_filtered)[[3]], names_biv)
})

# 7.
test_that("filter_season_data selects exactly the summer (JJA) dates, values stay aligned", {
  full_dates <- seq(as.Date("2018-01-01"), as.Date("2021-12-31"), by = "day")
  summer_dates <- full_dates[as.numeric(format(full_dates, "%m")) %in% 6:8]

  # Sentinel array: every (time, location, variable) cell encodes its time index,
  # so the filtered values can be matched back to dates_filtered.
  sentinel <- array(rep(seq_along(full_dates), times = 108 * 3),
    dim = c(length(full_dates), 108, 3), dimnames = list(NULL, NULL, names)
  )
  result <- filter_season_data(sentinel, full_dates, summer, names = names)

  expect_equal(length(result$dates_filtered), 368L) # 4 years of JJA, leap year 2020 included
  expect_identical(result$dates_filtered, summer_dates)
  expect_equal(dim(result$data_filtered), c(368L, 108L, 3L))
  # Each row of data_filtered must come from the matching date of dates_filtered
  expect_equal(as.numeric(result$data_filtered[, 1, 1]), match(result$dates_filtered, full_dates))
  # Rows are sorted by date
  expect_false(is.unsorted(result$dates_filtered))
  # No date outside JJA leaks in
  expect_true(all(format(result$dates_filtered, "%m") %in% c("06", "07", "08")))
})

# 8.
test_that("filter_season_data picks the right days for a summer subset of a longer series", {
  # The user keeps 2018-2021 out of 2011-2021 (as in vignettes/MSTWeatherGen.Rmd):
  # selecting JJA must only depend on the days actually present in `dates`.
  real_dates <- seq(as.Date("2011-01-01"), as.Date("2021-12-31"), by = "day")
  keep <- seq(as.Date("2018-01-01"), as.Date("2021-12-31"), by = "day")
  real_dates <- real_dates[real_dates %in% keep]
  summer_dates <- keep[as.numeric(format(keep, "%m")) %in% 6:8]

  sentinel <- array(rep(seq_along(real_dates), times = 2 * 2),
    dim = c(length(real_dates), 2, 2),
    dimnames = list(NULL, NULL, c("Precipitation", "Wind"))
  )
  result <- filter_season_data(sentinel, real_dates, summer, names = c("Precipitation", "Wind"))

  expect_identical(result$dates_filtered, summer_dates)
  expect_equal(length(result$dates_filtered), 368L)
  expect_equal(as.numeric(result$data_filtered[, 1, 1]), match(result$dates_filtered, real_dates))
})

# 9.
test_that("filter_season_data handles a season wrapping around the new year (Dec -> Feb)", {
  # One calendar year so the Dec -> Jan wrap is unambiguous
  year_dates <- seq(as.Date("2019-01-01"), as.Date("2019-12-31"), by = "day")
  winter <- list(min_day = 1, max_day = 28, min_month = 12, max_month = 2)
  sentinel <- array(rep(seq_along(year_dates), times = 2 * 2),
    dim = c(length(year_dates), 2, 2),
    dimnames = list(NULL, NULL, c("Precipitation", "Wind"))
  )
  result <- filter_season_data(sentinel, year_dates, winter, names = c("Precipitation", "Wind"))
  kept <- as.character(result$dates_filtered)

  # January at the start of the year, December at the end: the season wraps
  expect_equal(kept[1], "2019-01-01")
  expect_equal(kept[length(kept)], "2019-12-31")
  expect_equal(length(kept), 90L) # 31 + 28 + 31
  # Everything kept lies in Jan/Feb or Dec
  expect_true(all(kept %in% c(
    as.character(seq(as.Date("2019-01-01"), as.Date("2019-02-28"), by = "day")),
    as.character(seq(as.Date("2019-12-01"), as.Date("2019-12-31"), by = "day"))
  )))
  # Nothing from the other seasons
  expect_false(any(format(result$dates_filtered, "%m") %in% c("03", "04", "05", "06", "07", "08", "09", "10", "11")))
  # Values still follow dates_filtered through the wrap
  expect_equal(as.numeric(result$data_filtered[, 1, 1]), match(result$dates_filtered, year_dates))
})

# 10.
test_that("filter_season_data skips the days before min_day / after max_day of the boundary months", {
  # A season restricted to Dec 10 -> Jan 20 must not include Dec 1-9 nor Jan 21-31
  year_dates <- seq(as.Date("2019-01-01"), as.Date("2019-12-31"), by = "day")
  narrow <- list(min_day = 10, max_day = 20, min_month = 12, max_month = 1)
  sentinel <- array(seq_along(year_dates),
    dim = c(length(year_dates), 2, 2),
    dimnames = list(NULL, NULL, c("Precipitation", "Wind"))
  )
  result <- filter_season_data(sentinel, year_dates, narrow, names = c("Precipitation", "Wind"))
  kept <- as.character(result$dates_filtered)

  expect_true(all(as.character(seq(as.Date("2019-01-10"), as.Date("2019-01-20"), by = "day")) %in% kept))
  expect_true(all(as.character(seq(as.Date("2019-12-10"), as.Date("2019-12-20"), by = "day")) %in% kept))
  expect_false("2019-12-01" %in% kept)
  expect_false("2019-12-09" %in% kept)
  expect_false("2019-01-21" %in% kept)
  expect_false("2019-01-31" %in% kept)
  expect_false(any(format(result$dates_filtered, "%m") %in% c("02", "03", "04", "05", "06", "07", "08", "09", "10", "11")))
  # Values follow the kept dates
  expect_equal(as.numeric(result$data_filtered[, 1, 1]), match(result$dates_filtered, year_dates))
})

# 11.
# KNOWN BUG (documents the current behaviour of season_indices, see R/Other_helper_functions.R):
# for a wrapped season (min_month > max_month), the end of the season is the last day of
# the month that holds min_day instead of max_day, so days after max_day of the first
# month are silently included (here Dec 21-31 leak into a Dec 10 -> Jan 20 season).
# This test pins the current (buggy) behaviour; tighten it to expect_false() once fixed.
test_that("filter_season_data: current behaviour of a wrapped season ending mid-month", {
  year_dates <- seq(as.Date("2019-01-01"), as.Date("2019-12-31"), by = "day")
  narrow <- list(min_day = 10, max_day = 20, min_month = 12, max_month = 1)
  sentinel <- array(seq_along(year_dates),
    dim = c(length(year_dates), 2, 2),
    dimnames = list(NULL, NULL, c("Precipitation", "Wind"))
  )
  kept <- as.character(
    filter_season_data(sentinel, year_dates, narrow, names = c("Precipitation", "Wind"))$dates_filtered
  )

  # BUG: the rest of December is added after Dec 20 (Dec 10..Dec 31 = 22 days)
  expect_true(all(as.character(seq(as.Date("2019-12-21"), as.Date("2019-12-31"), by = "day")) %in% kept))
  expect_equal(sum(grepl("^2019-12-", kept)), 22L)
})

# 12.
test_that("filter_season_data: winter on a series starting mid-winter keeps the data it has", {
  # `dates` starts 2018-01-01 (shipped data): the first winter can only start there,
  # and every later winter must start on Dec 1 (none lost, none duplicated).
  full_dates <- seq(as.Date("2018-01-01"), as.Date("2021-12-31"), by = "day")
  winter <- list(min_day = 1, max_day = 28, min_month = 12, max_month = 2)
  sentinel <- array(rep(seq_along(full_dates), times = 2 * 2),
    dim = c(length(full_dates), 2, 2),
    dimnames = list(NULL, NULL, c("Precipitation", "Wind"))
  )
  kept <- as.character(
    filter_season_data(sentinel, full_dates, winter, names = c("Precipitation", "Wind"))$dates_filtered
  )

  expect_equal(kept[1], "2018-01-01") # data starts mid-winter: winter begins with the data
  for (y in 2018:2021) expect_true(sprintf("%d-12-01", y) %in% kept)
  # Years 2019-2021 are complete winters (Jan 1 -> Feb 28/29), 2018 only has Jan-Feb
  expect_true(all(sprintf("%d-01-01", 2019:2021) %in% kept))
  # max_day is taken literally: with max_day = 28, February 29 of the leap year 2020 is dropped
  expect_false("2020-02-29" %in% kept)
  # Everything kept lies in Jan/Feb or Dec
  expect_true(all(format(as.Date(kept), "%m") %in% c("01", "02", "12")))
})
