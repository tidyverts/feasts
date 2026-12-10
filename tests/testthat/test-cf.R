context("test-cf")

dt <- tsibble::tsibble(idx = 1:25, y = rnorm(25), x = rnorm(25), index = idx)

test_that("ACF", {
  cf <- ACF(dt, y)
  expect_equal(
    cf$acf,
    as.numeric(stats::acf(dt$y, plot = FALSE)$acf)[-1]
  )

  expect_message(
    NROW(ACF(dt, lag_max = 5)),
    "Response variable not specified"
  ) %>%
    expect_identical(5L)

  expect_warning(
    ACF(dt, y, x),
    "ACF currently only supports one column"
  )
})

test_that("PACF", {
  cf <- PACF(dt, y)
  expect_equal(
    cf$pacf,
    as.numeric(stats::pacf(dt$y, plot = FALSE)$acf)
  )

  lifecycle::expect_deprecated(
    acf <- ACF(dt, y, type = "part") # Testing also partial matching of "partial"
  )
  names(acf) <- c("lag", "pacf") # Overwrite names c("lag", "acf")
  expect_identical(
    as_tsibble(cf),
    acf
  )

  expect_message(
    NROW(PACF(dt, lag_max = 5)),
    "Response variable not specified"
  ) %>%
    expect_identical(5L)

  expect_warning(
    PACF(dt, y, x),
    "PACF currently only supports one column"
  )
})


test_that("CCF", {
  cf <- CCF(dt, y, x)
  expect_equal(
    cf$ccf,
    as.numeric(stats::ccf(dt$x, dt$y, plot = FALSE)$acf)
  )

  expect_message(
    NROW(CCF(dt, lag_max = 5)),
    "Response variable not specified"
  ) %>%
    expect_identical(11L)

  expect_warning(
    CCF(dt, y, x, x),
    "CCF currently only supports two columns"
  )
})


test_that("default lag_max spans two seasonal periods", {
  hourly <- function(n) tsibble::tsibble(
    t = as.POSIXct("2020-01-06", tz = "UTC") + 3600 * seq_len(n),
    y = rnorm(n), index = t
  )
  # Two weeks for hourly data observed for at least four weeks
  expect_equal(NROW(ACF(hourly(24 * 7 * 5), y)), 2L * 168L)
  expect_equal(NROW(PACF(hourly(24 * 7 * 5), y)), 2L * 168L)
  # Otherwise two days, when the weekly period isn't observed four times
  expect_equal(NROW(ACF(hourly(24 * 7 * 3), y)), 2L * 24L)

  # Two years for monthly data, if longer than 10*log10(N)
  monthly <- tsibble::tsibble(
    i = tsibble::yearmonth(0:119), y = rnorm(120), index = i
  )
  expect_equal(NROW(ACF(monthly, y)), 24L)
  expect_equal(NROW(CCF(monthly, y, y)), 2L * 24L + 1L)

  # The seasonal default is limited to 1000 lags
  expect_equal(cf_lag_max(NULL, 1e5, 1, c(48, 336, 17532)), 672L)
  expect_equal(cf_lag_max(NULL, 1e5, 1, c(288, 2016)), 576L)
  expect_equal(cf_lag_max(NULL, 30, 1, numeric()), floor(10 * log10(30)))
  # An explicit lag_max is kept
  expect_equal(cf_lag_max(5, 1e5, 1, c(48, 336)), 5L)
})

test_that("ACF() lags are mixtime durations", {
  skip_if_not_installed("mixtime")
  mt <- tsibble::tsibble(
    i = mixtime::yearmonth(0:35), y = rnorm(36), index = i
  )
  cf <- ACF(mt, y, lag_max = 12)
  expect_equal(cf$acf, as.numeric(stats::acf(mt$y, lag.max = 12, plot = FALSE)$acf)[-1])

  # Lags are durations of the interval (e.g. 1 to 12 months)
  expect_true(all(mixtime::time_is_duration(cf$lag)))
  expect_equal(as.numeric(cf$lag), 1:12)
  expect_true(all(cf$lag == mixtime::months(1:12)))
  expect_identical(tsibble::interval(cf), tsibble::interval(mt))

  # Cross-correlations have negative lags
  mt$x <- rnorm(36)
  cf <- CCF(mt, y, x, lag_max = 2)
  expect_true(all(cf$lag == mixtime::months(-2:2)))

  # Irregular series are lagged by observation
  irr <- tsibble::tsibble(i = c(1, 3, 10, 11, 15), y = rnorm(5), index = i, regular = FALSE)
  expect_warning(cf <- ACF(irr, y), "irregular interval")
  expect_true(all(mixtime::time_is_duration(cf$lag)))
  expect_equal(as.numeric(cf$lag), seq_len(nrow(cf)))
})

test_that("ACF() lags use the time unit of each series", {
  x <- c(mixtime::yearmonth(0:59), mixtime::yearquarter(0:19))
  ts <- tsibble::tsibble(
    k = rep(c("m", "q"), c(60, 20)), i = x, y = rnorm(80),
    index = i, key = k
  )
  cf <- ACF(ts, y, lag_max = 4)
  lag <- cf$lag
  expect_true(all(mixtime::time_is_duration(lag)))
  expect_equal(format(lag[cf$k == "m"][1]), "1 month")
  expect_equal(format(lag[cf$k == "q"][1]), "1 quarter")
})

test_that("Sample estimator matches stats::acf(), pacf() and ccf()", {
  series <- list(as.numeric(USAccDeaths), as.numeric(lynx), as.numeric(ldeaths))
  if (requireNamespace("tsibbledata", quietly = TRUE)) {
    series <- c(series, list(tsibbledata::aus_production$Beer))
  }
  for (x in series) {
    d <- tsibble::tsibble(t = seq_along(x), y = x, z = sqrt(abs(x)) + seq_along(x), index = t)
    expect_equal(ACF(d, y)$acf, as.numeric(stats::acf(x, plot = FALSE)$acf)[-1])
    expect_equal(
      ACF(d, y, type = "covariance", lag_max = 15)$acf,
      as.numeric(stats::acf(x, plot = FALSE, type = "covariance", lag.max = 15)$acf)[-1]
    )
    expect_equal(
      ACF(d, y, estimator = acvf_sample(demean = FALSE))$acf,
      as.numeric(stats::acf(x, plot = FALSE, demean = FALSE)$acf)[-1]
    )
    expect_equal(PACF(d, y)$pacf, as.numeric(stats::pacf(x, plot = FALSE)$acf))
    expect_equal(
      PACF(d, y, lag_max = 30)$pacf,
      as.numeric(stats::pacf(x, plot = FALSE, lag.max = 30)$acf)
    )
    expect_equal(CCF(d, y, z)$ccf, as.numeric(stats::ccf(d$z, d$y, plot = FALSE)$acf))
    expect_equal(
      as.numeric(CCF(d, y, z)$lag),
      as.numeric(stats::ccf(d$z, d$y, plot = FALSE)$lag)
    )
    expect_equal(
      CCF(d, y, z, type = "covariance", estimator = "sample")$ccf,
      as.numeric(stats::ccf(d$z, d$y, plot = FALSE, type = "covariance")$acf)
    )
  }

  # Lags are limited to one less than the number of observations
  expect_equal(NROW(ACF(dt, y, lag_max = 100)), 24L)
  expect_equal(NROW(PACF(dt, y, lag_max = 100)), 24L)
  expect_equal(NROW(CCF(dt, y, x, lag_max = 100)), 49L)

  # Missing values
  na <- dt
  na$y[c(5, 12)] <- NA
  expect_equal(
    ACF(na, y, na.action = na.pass)$acf,
    as.numeric(stats::acf(na$y, plot = FALSE, na.action = na.pass)$acf)[-1]
  )
  expect_equal(
    ACF(na, y)$acf,
    as.numeric(stats::acf(na$y, plot = FALSE, na.action = na.contiguous)$acf)[-1]
  )
})

test_that("Tapered estimator matches the previous implementation", {
  # Expected values computed with `tapered = TRUE` before the estimators were
  # refactored (feasts 0.5.0.9000).
  usacc <- tsibble::as_tsibble(USAccDeaths)
  lynx <- tsibble::as_tsibble(lynx)
  expect_equal(ACF(usacc, value, lag_max = 20, estimator = "tapered")$acf, c(
    0.600050222, 0.3574214482, 0.06241929219, -0.1638953353, -0.2801660528,
    -0.3759327929, -0.313072438, -0.2413454698, -0.0552532789, 0.176312357,
    0.3813142962, 0.5138558071, 0.3810510969, 0.1941945943, -0.03742737429,
    -0.1843384767, -0.2513887251, -0.3035097934, -0.236220836, -0.1850640314
  ), tolerance = 1e-8)
  expect_equal(PACF(usacc, value, lag_max = 20, estimator = "tapered")$pacf, c(
    0.600050222, -0.004123545703, -0.2351223467, -0.1811585088,
    -0.07679747399, -0.1644790376, 0.005269979308, -0.04420710261,
    0.1009951131, 0.1947477345, 0.2046973999, 0.1751039342, -0.1342722738,
    -0.1261150973, -0.09368937849, 0.02210853863, 0.0683021088, -0.008983985121,
    0.04959404523, -0.04446812533
  ), tolerance = 1e-8)
  expect_equal(ACF(lynx, value, lag_max = 20, estimator = acvf_tapered())$acf, c(
    0.6416369518, 0.2131411658, -0.1831026927, -0.414621244, -0.4782610249,
    -0.3850893226, -0.1331313254, 0.214517503, 0.476848709, 0.4882767273,
    0.266356815, -0.03770567288, -0.28947493, -0.4261422126, -0.4373831763,
    -0.3214749442, -0.08039019046, 0.2112161069, 0.4005967508, 0.379183983
  ), tolerance = 1e-8)
  expect_equal(PACF(lynx, value, lag_max = 20, estimator = acvf_tapered())$pacf, c(
    0.6416369518, -0.3375082943, -0.2867161441, -0.1499530919,
    -0.1425114792, -0.0835192854, 0.09533680464, 0.2332214724, 0.1615687818,
    -0.03596515676, -0.1154701229, -0.07280714295, -0.04374005045,
    -0.05091681986, -0.08433891574, -0.1067656918, -0.04273114202,
    0.05401797863, 0.05895982104, -0.0146994985
  ), tolerance = 1e-8)

  # Default lag_max (two years of monthly data), and covariances from the
  # tapered estimator
  cf <- ACF(usacc, value, estimator = "tapered")
  expect_equal(NROW(cf), 24L)
  expect_equal(
    ACF(usacc, value, estimator = "tapered", type = "covariance")$acf,
    cf$acf * mean((usacc$value - mean(usacc$value))^2)
  )

  # Deprecated `tapered` argument
  lifecycle::expect_deprecated(old <- ACF(usacc, value, lag_max = 10, tapered = TRUE))
  expect_equal(old, ACF(usacc, value, lag_max = 10, estimator = "tapered"))
  lifecycle::expect_deprecated(old <- PACF(usacc, value, lag_max = 10, tapered = TRUE))
  expect_equal(old, PACF(usacc, value, lag_max = 10, estimator = "tapered"))

  # Tapered estimates are univariate
  expect_error(CCF(dt, y, x, estimator = "tapered"), "univariate")
})

test_that("Autocovariance estimator specifications", {
  expect_s3_class(acvf_sample(), "acvf_estimator")
  expect_s3_class(acvf_tapered(), "acvf_estimator")
  expect_output(print(acvf_tapered()), "<acvf estimator: tapered>")
  expect_true(acvf_sample()$multivariate)
  expect_false(acvf_tapered()$multivariate)

  expect_error(ACF(dt, y, estimator = "nope"), "Unknown `estimator`")
  expect_error(ACF(dt, y, estimator = 1), "must be a string or a <acvf_estimator>")

  # Deprecated `demean` argument
  lifecycle::expect_deprecated(old <- ACF(dt, y, demean = FALSE))
  expect_equal(old, ACF(dt, y, estimator = acvf_sample(demean = FALSE)))
})

test_that("cf_values() computes correlation functions of numeric matrices", {
  x <- cbind(dt$y, dt$x)
  out <- cf_values(x, "sample", "ccf", lag_max = 3)
  expect_identical(out$lag, -3:3)
  expect_equal(out$value, as.numeric(stats::ccf(dt$x, dt$y, lag.max = 3, plot = FALSE)$acf))
  # The full autocovariance array is available, including both autocovariances
  expect_equal(dim(out$acvf), c(4L, 2L, 2L))
  expect_equal(
    out$acvf,
    stats::acf(x, lag.max = 3, type = "covariance", plot = FALSE)$acf
  )

  out <- cf_values(dt$y, acvf_sample(), "pacf", lag_max = 4)
  expect_identical(out$lag, 1:4)
  expect_equal(out$value, as.numeric(stats::pacf(dt$y, lag.max = 4, plot = FALSE)$acf))
})

test_that("Uncertainty specifications", {
  expect_s3_class(cf_bartlett(), "cf_uncertainty")
  expect_output(print(cf_bartlett()), "<cf uncertainty: bartlett>")
  expect_identical(cf_bartlett()$kind, "analytic")

  # Given by name
  expect_equal(
    ACF(dt, y, uncertainty = "bartlett"),
    ACF(dt, y, uncertainty = cf_bartlett())
  )
  expect_error(ACF(dt, y, uncertainty = "nope"), "Unknown `uncertainty`")
  expect_error(ACF(dt, y, uncertainty = 1), "must be a string or a <cf_uncertainty>")

  # Unsupported combinations
  expect_error(
    ACF(dt, y, estimator = "tapered", uncertainty = "bartlett"),
    "doesn't support the `tapered` estimator"
  )
  expect_error(
    ACF(dt, y, type = "covariance", uncertainty = "bartlett"),
    "only supports `type = \"correlation\"`"
  )
  expect_error(
    CCF(dt, y, x, type = "covariance", uncertainty = "bartlett"),
    "only supports `type = \"correlation\"`"
  )
})

test_that("Uncertainty gives distributions and point estimates", {
  for (fn in list(ACF, PACF)) {
    plain <- fn(dt, y)
    cf <- fn(dt, y, uncertainty = "bartlett")
    measure <- names(plain)[2]
    expect_identical(names(cf), c("lag", measure, ".estimate"))
    expect_true(distributional::is_distribution(cf[[measure]]))
    expect_type(cf$.estimate, "double")
    expect_equal(cf$.estimate, plain[[measure]])
    expect_equal(cf$lag, plain$lag)
    expect_s3_class(cf, "tbl_cf")
    expect_equal(mean(cf[[measure]]), cf$.estimate)
  }
  plain <- CCF(dt, y, x)
  cf <- CCF(dt, y, x, uncertainty = "bartlett")
  expect_identical(names(cf), c("lag", "ccf", ".estimate"))
  expect_equal(cf$.estimate, plain$ccf)

  # Without uncertainty the output is unchanged
  expect_identical(names(plain), c("lag", "ccf"))
  expect_type(plain$ccf, "double")
})

test_that("Bartlett standard errors", {
  x <- as.numeric(USAccDeaths)
  d <- tsibble::tsibble(t = seq_along(x), y = x, z = as.numeric(ldeaths)[1:72], index = t)
  sigma <- function(dist) vapply(distributional::parameters(dist)$sigma, identity, numeric(1))

  # As plot.acf(ci.type = "ma"): clim0 * sqrt(cumsum(c(1, 2 * acf[-1]^2)))
  cf <- ACF(d, y, lag_max = 20, uncertainty = "bartlett")
  r <- stats::acf(x, lag.max = 20, plot = FALSE)
  se <- sqrt(cumsum(c(1, 2 * r$acf[-1]^2))) / sqrt(r$n.used)
  expect_equal(sigma(cf$acf), se[-length(se)])
  expect_equal(
    quantile(cf$acf, 0.975),
    cf$.estimate + qnorm(0.975) * se[-length(se)]
  )

  # Quenouille's standard error for the PACF
  cf <- PACF(d, y, uncertainty = "bartlett")
  expect_equal(sigma(cf$pacf), rep(1 / sqrt(72), nrow(cf)))

  # Bartlett's (1955) variance of cross-correlations of uncorrelated series
  cf <- CCF(d, y, z, lag_max = 10, uncertainty = "bartlett")
  ry <- stats::acf(d$y, lag.max = 10, plot = FALSE)$acf[-1]
  rz <- stats::acf(d$z, lag.max = 10, plot = FALSE)$acf[-1]
  expect_equal(sigma(cf$ccf), rep(sqrt((1 + 2 * sum(ry * rz)) / 72), 21))

  # n is the number of observations after handling missing values
  na <- d
  na$y[1:2] <- NA
  cf <- PACF(na, y, uncertainty = "bartlett")
  expect_equal(sigma(cf$pacf), rep(1 / sqrt(70), nrow(cf)))
})

test_that("Uncertainty of keyed data", {
  kd <- tsibble::tsibble(
    k = rep(c("a", "b"), c(40, 30)), t = c(1:40, 1:30), y = rnorm(70),
    index = t, key = k
  )
  cf <- ACF(kd, y, uncertainty = "bartlett")
  plain <- ACF(kd, y)
  expect_equal(cf$.estimate, plain$acf)
  expect_equal(cf$k, plain$k)
  expect_equal(
    vapply(distributional::parameters(cf$acf[cf$k == "b"])$sigma, identity, numeric(1)),
    sqrt(cumsum(c(1, 2 * plain$acf[plain$k == "b"]^2)) / 30)[seq_len(sum(plain$k == "b"))]
  )
})

test_that("Linear process bootstrap", {
  usacc <- tsibble::as_tsibble(USAccDeaths)
  expect_s3_class(cf_lpb(), "cf_uncertainty")
  expect_output(print(cf_lpb()), "<cf uncertainty: lpb>")
  expect_identical(cf_lpb()$times, 100L)
  expect_error(cf_lpb(times = 0), "positive whole number")

  set.seed(1)
  cf <- ACF(usacc, value, lag_max = 10, uncertainty = cf_lpb(times = 20))
  expect_identical(names(cf), c("lag", "acf", ".estimate"))
  expect_s3_class(cf$acf, "distribution")
  expect_identical(lengths(distributional::parameters(cf$acf)$x), rep(20L, 10))
  expect_equal(cf$.estimate, ACF(usacc, value, lag_max = 10)$acf)

  # Respects the RNG, and works with PACF() and any estimator
  set.seed(1)
  expect_equal(ACF(usacc, value, lag_max = 10, uncertainty = cf_lpb(times = 20)), cf)
  set.seed(1)
  cf <- PACF(usacc, value, lag_max = 5, estimator = "tapered", uncertainty = "lpb")
  expect_identical(lengths(distributional::parameters(cf$pacf)$x), rep(100L, 5))

  # Univariate only
  expect_error(CCF(dt, y, x, uncertainty = "lpb"), "only supports univariate series")
})

test_that("Linear process bootstrap matches forecast::taperedacf()", {
  skip_if_not_installed("forecast")
  for (x in list(USAccDeaths, lynx)) {
    d <- tsibble::as_tsibble(x)
    set.seed(2024)
    cf <- ACF(d, value, lag_max = 20, estimator = "tapered",
              uncertainty = cf_lpb(times = 100))
    set.seed(2024)
    fc <- forecast::taperedacf(x, lag.max = 20, plot = FALSE, nsim = 100)
    expect_equal(cf$.estimate, unname(fc$z))
    expect_equal(quantile(cf$acf, 0.025), unname(fc$lower))
    expect_equal(quantile(cf$acf, 0.975), unname(fc$upper))

    set.seed(2024)
    cf <- PACF(d, value, lag_max = 20, estimator = "tapered", uncertainty = "lpb")
    set.seed(2024)
    fc <- forecast::taperedpacf(x, lag.max = 20, plot = FALSE, nsim = 100)
    expect_equal(cf$.estimate, unname(fc$z))
    expect_equal(quantile(cf$pacf, 0.025), unname(fc$lower))
    expect_equal(quantile(cf$pacf, 0.975), unname(fc$upper))
  }
})

test_that("Moving block bootstrap", {
  usacc <- tsibble::as_tsibble(USAccDeaths)
  expect_output(print(cf_block()), "<cf uncertainty: block>")
  expect_identical(cf_block()$times, 1000L)
  expect_error(cf_block(block_size = 0), "`block_size` must be")
  samples <- function(dist) distributional::parameters(dist)$x

  # Replicates are sampled in blocks of consecutive rows, with the default size
  # being the larger of the seasonal period and the cube root of n.
  x <- matrix(1:20, ncol = 2)
  set.seed(1)
  reps <- cf_block(block_size = 3)$fn(x, 4)
  expect_length(reps, 4)
  for (r in reps) {
    expect_identical(dim(r), dim(x))
    expect_identical(r[, 2], r[, 1] + 10L)
    expect_true(all(diff(r[1:3, 1]) == 1))
  }
  set.seed(1)
  starts <- vapply(cf_block()$fn(matrix(1:100), 50, period = 1), function(r) r[1:5], numeric(5))
  expect_true(all(diff(starts) == 1)) # blocks of ceiling(100^(1/3)) = 5
  set.seed(1)
  starts <- vapply(cf_block()$fn(matrix(1:100), 50, period = 12), function(r) r[1:12], numeric(12))
  expect_true(all(diff(starts) == 1))

  expect_identical(cf_period(usacc), 12)
  expect_identical(cf_period(dt), 1)

  # All measures, with any estimator
  for (fn in list(ACF, PACF)) {
    for (estimator in c("sample", "tapered")) {
      set.seed(1)
      cf <- fn(usacc, value, lag_max = 8, estimator = estimator,
               uncertainty = cf_block(times = 10))
      measure <- names(cf)[2]
      expect_identical(names(cf), c("lag", measure, ".estimate"))
      expect_identical(lengths(samples(cf[[measure]])), rep(10L, 8))
      expect_equal(cf$.estimate, fn(usacc, value, lag_max = 8, estimator = estimator)[[measure]])
    }
  }
  set.seed(1)
  cf <- CCF(dt, y, x, lag_max = 3, uncertainty = cf_block(times = 10))
  expect_identical(names(cf), c("lag", "ccf", ".estimate"))
  expect_equal(cf$.estimate, CCF(dt, y, x, lag_max = 3)$ccf)

  # The ith value of every lag's sample is from the ith replicate
  set.seed(42)
  cf <- CCF(dt, y, x, lag_max = 3, uncertainty = cf_block(times = 5, block_size = 4))
  set.seed(42)
  reps <- cf_block(times = 5, block_size = 4)$fn(cbind(dt$y, dt$x), 5)
  for (i in 1:5) {
    expect_equal(
      vapply(samples(cf$ccf), function(s) s[i], numeric(1)),
      cf_values(reps[[i]], "sample", "ccf", lag_max = 3)$value
    )
  }

  # The cross-correlation is kept by resampling rows jointly
  set.seed(1)
  z <- tsibble::tsibble(t = 1:200, y = rnorm(200), index = t)
  z$x <- z$y + rnorm(200, sd = 0.1)
  cf <- CCF(z, y, x, lag_max = 2, uncertainty = cf_block(times = 50))
  expect_true(all(quantile(cf$ccf[as.numeric(cf$lag) == 0], 0.025) > 0.9))
})

test_that("Bootstrap uncertainty of keyed data", {
  kd <- tsibble::tsibble(
    k = rep(c("a", "b"), c(40, 30)), t = c(1:40, 1:30), y = rnorm(70),
    index = t, key = k
  )
  set.seed(1)
  cf <- PACF(kd, y, uncertainty = cf_block(times = 7))
  plain <- PACF(kd, y)
  expect_equal(cf$.estimate, plain$pacf)
  expect_equal(cf$k, plain$k)
  expect_identical(unique(lengths(distributional::parameters(cf$pacf)$x)), 7L)
})
