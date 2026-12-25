context("test-features")

www_usage <- as_tsibble(WWWusage)
lung_deaths_long <- as_tsibble(cbind(mdeaths, fdeaths))
lung_deaths_wide <- as_tsibble(cbind(mdeaths, fdeaths), pivot_longer = FALSE)

test_that("guerrero()", {
  ft <- features(www_usage, value, guerrero)
  expect_equal(dim(ft), c(1,1))
  expect_equal(ft$lambda_guerrero, 0.360, tolerance = 0.001)

  ft <- features(lung_deaths_long, value, guerrero)
  expect_equal(dim(ft), c(2,2))
  expect_equal(ft$lambda_guerrero, c(-0.9, 0.321), tolerance = 0.001)
})

test_that("unit root features", {
  skip_if_not_installed("urca")
  ft <- features(www_usage, value, list(unitroot_kpss, unitroot_pp, unitroot_ndiffs))
  expect_equal(ft$kpss_pvalue < 0.05, as.logical(ft$ndiffs))
  expect_equal(ft$pp_pvalue, 0.1)

  ft <- features(lung_deaths_long, value, list(feat_stl, unitroot_nsdiffs))
  expect_equal(ft$seasonal_strength_year >= 0.64, as.logical(ft$nsdiffs))
  expect_named(
    ft,
    c("key", "trend_strength", "seasonal_strength_year", "seasonal_peak_year",
      "seasonal_trough_year", "spikiness", "linearity", "curvature",
      "stl_e_acf1", "stl_e_acf10", "nsdiffs")
  )
})

test_that("basic features", {
  basic_features <- list(n_crossing_points, longest_flat_spot, feat_spectral,
                         var_tiled_var, var_tiled_mean)
  ft <- features(www_usage, value, basic_features)
  expect_equivalent(
    as.list(ft),
    list(n_crossing_points = 7L, longest_flat_spot = 13L, entropy = 0.461, var_tiled_var = 0.0139, var_tiled_mean = 0.988),
    tolerance = 0.01
  )
})


test_that("*cf features", {
  cf_features <- list(feat_acf, feat_pacf)
  ft <- features(www_usage, value, cf_features)
  expect_equivalent(
    as.list(ft),
    list(acf1 = 0.960, acf10 = 4.19,
         diff1_acf1 = 0.792, diff1_acf10 = 1.41,
         diff2_acf1 = 0.174, diff2_acf10 = 0.334,
         pacf5 = 1.04, diff1x_pacf5 = 0.802, diff2x_pacf5 = 0.222),
    tolerance = 0.01
  )
})


test_that("*shift features", {
  shift_features <- list(shift_level_max, shift_var_max, shift_kl_max)
  ft <- features(www_usage, value, shift_features)
  expect_equivalent(
    as.list(ft),
    list(shift_level_max = 71.7, shift_level_index = 84,
         shift_var_max = 749, shift_var_index = 54,
         shift_kl_max = 1.44, shift_kl_index = 57),
    tolerance = 0.01
  )
})

test_that("model based features", {
  skip_if_not_installed("fracdiff")
  model_features <- list(stat_arch_lm, coef_hurst, feat_stl)
  ft <- features(www_usage, value, model_features)
  expect_equivalent(
    as.list(ft),
    list(
      stat_arch_lm = 0.990, coef_hurst = 0.998,
      trend_strength = 0.992, spikiness = 0.0273,
      linearity = 178, curvature = 44,
      stl_e_acf1 = 0.618, stl_e_acf10 = 0.619),
    tolerance = 0.01
  )

  ft <- features(lung_deaths_wide, fdeaths, feat_stl)
  expect_equivalent(
    as.list(ft),
    list(trend_strength = 0.1191, seasonal_strength_year = 0.8832,
         seasonal_peak_year = 2, seasonal_trough_year = 8, spikiness = 23968.457,
         linearity = -147.5444, curvature = 13.0048, stl_e_acf1 = 0.024,
         stl_e_acf10 = 0.194),
    tolerance = 0.01
  )
})

test_that("features use mixtime times for a mixtime index", {
  set.seed(1)
  # Index starts in March, the seasonal pattern peaks in April
  mt <- tsibble::tsibble(
    i = mixtime::yearmonth(2:61), y = sin(2*pi*(2:61)/12) + rnorm(60, sd = 0.1),
    index = i
  )
  ft <- features(mt, y, list(feat_stl, shift_level_max))
  expect_equal(nrow(ft), 1L)
  expect_true(mixtime::time_is_cyclical_free(ft$seasonal_peak_year))
  expect_true(ft$seasonal_peak_year == mixtime::month_of_year(4))
  expect_true(ft$seasonal_trough_year == mixtime::month_of_year(10))
  expect_true(mixtime::time_is_linear(ft$shift_level_index))
  expect_true(ft$shift_level_index %in% mt$i)

  # Daily data with a weekly pattern peaking on Saturdays (1970-01-01 is a Thursday)
  dt <- tsibble::tsibble(
    i = mixtime::date(0:139), y = sin(2*pi*(0:139)/7) + rnorm(140, sd = 0.1),
    index = i
  )
  ft <- features(dt, y, feat_stl)
  expect_true(ft$seasonal_peak_week == mixtime::day_of_week(6))

  # Positions are taken in local time
  x <- mixtime::datetime(c(0, 3600*5), tz = "Australia/Melbourne")
  pos <- cyclical_free_position(x, mixtime::cal_gregorian$day(1L))
  expect_true(all(mixtime::time_is_cyclical_free(pos)))
  expect_true(all(pos == mixtime::time_of_day(c(10, 15) * 3600)))
  # including offsets that aren't whole chronons (00:00 UTC is 05:30 IST)
  x <- mixtime::linear_time(
    c(0, 20), chronon = mixtime::cal_gregorian$hour(1L, tz = "Asia/Kolkata")
  )
  pos <- cyclical_free_position(x, mixtime::cal_gregorian$day(1L))
  expect_true(all(pos == mixtime::cyclical_time(c(5, 1), hour(1L), day(1L))))

  # Legacy tsibble indices also give cyclical times
  lt <- tsibble::tsibble(
    i = tsibble::yearmonth("1970 Mar") + 0:59, y = mt$y, index = i
  )
  ft <- features(lt, y, feat_stl)
  expect_true(mixtime::time_is_cyclical_free(ft$seasonal_peak_year))
  expect_true(ft$seasonal_peak_year == mixtime::month_of_year(4))

  # Without an index (or a calendar period), positions are unitless cyclical times
  ft <- features(mt, y, ~ feat_stl(., .period = 12))
  expect_true(mixtime::time_is_cyclical_free(ft$seasonal_peak_12))
  ft <- feat_stl(mt$y, .period = 12)
  expect_true(mixtime::is_mixtime(ft$seasonal_peak_12))
  expect_true(ft$seasonal_peak_12 == mixtime::cyclical_time(
    which.max(sin(2*pi*(2:13)/12)),
    mixtime::mt_unit(1L), cycle = mixtime::mt_unit(12L)
  ))
})

test_that("feat_stl() ignores arguments for other features", {
  x <- as.numeric(USAccDeaths)
  expect_identical(feat_stl(x, 12, na.action = na.omit, lags = 2), feat_stl(x, 12))
  expect_false(identical(feat_stl(x, 12, robust = TRUE), feat_stl(x, 12)))
})

test_that("shift_level_max is signed", {
  up <- c(rep(0, 50), rep(10, 50))
  down <- c(rep(0, 50), rep(-10, 50))
  expect_equal(shift_level_max(up)[["shift_level_max"]], 10)
  expect_equal(shift_level_max(down)[["shift_level_max"]], -10)
  expect_equal(
    shift_level_max(up)[["shift_level_index"]],
    shift_level_max(down)[["shift_level_index"]]
  )
  # Largest magnitude wins, keeping its sign
  mixed <- c(rep(0, 40), rep(5, 40), rep(-3, 40))
  expect_equal(shift_level_max(mixed)[["shift_level_max"]], -8)
  expect_equal(shift_level_max(mixed)[["shift_level_index"]], 81)
})

test_that("sliding window features only use complete windows", {
  # The first value is far from the level of the first window
  x <- c(100, rep(0:1, length.out = 39), rep(20:21, length.out = 40))
  expect_equal(shift_level_max(x, .size = 10)[["shift_level_max"]], 20)
  expect_equal(shift_level_max(x, .size = 10)[["shift_level_index"]], 41)

  x <- c(50, -50, rep(0:1, length.out = 38), rep(c(0, 5), length.out = 40))
  full <- vapply(1:71, function(i) var(x[i + 0:9]), numeric(1L))
  expect_equal(
    shift_var_max(x, .size = 10)[["shift_var_max"]],
    max(abs(diff(full, 10)))
  )

  x <- c(rep(0:1, length.out = 40), 100)
  expect_equal(var_tiled_mean(x, .size = 10)[["var_tiled_mean"]], 0)
})

test_that("shift_kl_max() only uses complete windows", {
  # The second value is far from the others, so it dominates the first windows
  x <- c(0, 30, rep(0:1, length.out = 38), rep(6:7, length.out = 40))
  expect_gt(shift_kl_max(x, .size = 10)[["shift_kl_index"]], 30)
})
