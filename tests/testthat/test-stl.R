context("test-stl")

expect_stl_equal_stats <- function(x, ..., tolerance = 1e-12){
  ref <- stats::stl(x, ...)
  fit <- engine_as_stats(x, ...)
  expect_equal(fit$seasonal[[1]], as.numeric(ref$time.series[, "seasonal"]), tolerance = tolerance)
  expect_equal(fit$trend, as.numeric(ref$time.series[, "trend"]), tolerance = tolerance)
  expect_equal(fit$remainder, as.numeric(ref$time.series[, "remainder"]), tolerance = tolerance)
  expect_equal(fit$weights, ref$weights, tolerance = tolerance)
  if (!is.character(list(...)[[1]])) {
    expect_equal(
      c(s = fit$windows$seasonal, t = fit$windows$trend, l = fit$windows$lowpass),
      ref$win
    )
  }
  expect_equal(c(s = fit$jumps$seasonal, t = fit$jumps$trend, l = fit$jumps$lowpass),
               ref$jump)
  expect_equal(c(s = fit$degrees$seasonal, t = fit$degrees$trend, l = fit$degrees$lowpass),
               ref$deg)
}

# ---- Equivalence with stats::stl() ------------------------------------------

test_that("STL engine is equivalent to stats::stl() for single seasonality", {
  set.seed(2026)
  series <- list(
    nottem = nottem, co2 = co2, UKgas = log(UKgas), USAccDeaths = USAccDeaths,
    AirPassengers = log(AirPassengers),
    weekly = ts(cumsum(rnorm(157)) + sin(2 * pi * (1:157) / 7), frequency = 7),
    hourly = ts(rnorm(24 * 9) + cos(2 * pi * (1:216) / 24), frequency = 24),
    biannual = ts(rnorm(15), frequency = 2),
    short = ts(rnorm(13), frequency = 6)
  )
  for (x in series) {
    expect_stl_equal_stats(x, s.window = 7)
    expect_stl_equal_stats(x, s.window = 13, s.degree = 1)
    expect_stl_equal_stats(x, s.window = 101, t.degree = 0)
    expect_stl_equal_stats(x, s.window = 9, t.window = 5, l.window = 3, l.degree = 0)
    expect_stl_equal_stats(x, s.window = 4, t.window = 30)
    expect_stl_equal_stats(x, s.window = 11, s.jump = 1, t.jump = 1, l.jump = 1)
    expect_stl_equal_stats(x, s.window = 21, s.jump = 4, t.jump = 7, l.jump = 2)
    expect_stl_equal_stats(x, s.window = 15, inner = 1)
    expect_stl_equal_stats(x, s.window = 15, inner = 5)
  }
})

test_that("STL engine is equivalent to stats::stl() with non-integer periods", {
  set.seed(1)
  x <- ts(sin(2 * pi * (1:300) / 7.5) + rnorm(300, sd = 0.1), frequency = 7.5)
  expect_stl_equal_stats(x, s.window = 7)
  x <- ts(rnorm(120), frequency = 365.25 / 7 / 4)
  expect_stl_equal_stats(x, s.window = 13)
})

test_that("STL rounds near-integer periods, as stats::ts() does", {
  y <- as.numeric(nottem)
  for (period in c(49 * (1/49) * 7, 12 - 1e-9, 12 + 1e-9)) {
    fit <- stl_engine(y, list(list(period = period, window = 11)))
    ref <- stats::stl(ts(y, frequency = period), s.window = 11)
    expect_equal(fit$seasonal[[1]], as.numeric(ref$time.series[, "seasonal"]), tolerance = 1e-12)
    expect_equal(fit$trend, as.numeric(ref$time.series[, "trend"]), tolerance = 1e-12)
  }
})

test_that("Robust STL engine is equivalent to stats::stl() when its median is exact", {
  set.seed(42)
  configs <- list(
    list(x = nottem, s.window = 7, outer = 11),
    list(x = USAccDeaths, s.window = 11, outer = 15),
    list(x = ts(rnorm(103), frequency = 7), s.window = 9, outer = 15),
    list(x = log(AirPassengers), s.window = 13, outer = 5),
    list(x = co2, s.window = 35, outer = 3)
  )
  n_checked <- 0
  for (cfg in configs) {
    for (inner in 1:2) {
      args <- list(cfg$x, s.window = cfg$s.window, robust = TRUE, inner = inner)
      if (!do.call(stats_stl_median_exact, c(args, outer = cfg$outer))) next
      n_checked <- n_checked + 1
      # Robustness weights amplify floating point differences across platforms
      do.call(expect_stl_equal_stats, c(args, outer = cfg$outer, tolerance = 1e-10))
    }
  }
  expect_gte(n_checked, 6)
})

test_that("Robustness weights use the exact median (unlike stats::stl())", {
  # At the 12th robustness iteration stats::stl() selects the wrong median
  x <- nottem
  expect_false(stats_stl_median_exact(x, s.window = 7, inner = 1, outer = 12))

  prev <- engine_as_stats(x, s.window = 7, inner = 1, outer = 11)
  fit <- engine_as_stats(x, s.window = 7, inner = 1, outer = 12)
  expect_equal(fit$weights, ref_rwt(as.numeric(x), prev$trend + prev$seasonal[[1]]))
})

test_that("Periodic STL closely matches stats::stl() and is exactly periodic", {
  for (x in list(nottem, USAccDeaths, ts(sin(1:100) + rnorm(100), frequency = 10))) {
    ref <- stats::stl(x, "periodic")
    fit <- engine_as_stats(x, s.window = "periodic")
    expect_equal(fit$seasonal[[1]], as.numeric(ref$time.series[, "seasonal"]), tolerance = 1e-5)
    expect_equal(fit$trend, as.numeric(ref$time.series[, "trend"]), tolerance = 1e-5)
    expect_equal(fit$windows$seasonal, Inf)

    period <- frequency(x)
    expect_equal(
      fit$seasonal[[1]],
      rep_len(fit$seasonal[[1]][seq_len(period)], length(x))
    )
    expect_equal(sum(fit$seasonal[[1]][seq_len(period)]), 0)
  }

  # Robust periodic seasonality is also exactly periodic
  fit <- engine_as_stats(nottem, s.window = "periodic", robust = TRUE)
  expect_equal(fit$seasonal[[1]], rep_len(fit$seasonal[[1]][1:12], length(nottem)))
})

# ---- Reference implementation ------------------------------------------------

test_that("R reference implementation is equivalent to stats::stl()", {
  x <- nottem
  expect_true(stats_stl_median_exact(x, s.window = 7, inner = 1, outer = 3))
  for (args in list(list(s.window = 7), list(s.window = 11, s.degree = 1, t.degree = 0),
                    list(s.window = 7, robust = TRUE, outer = 3))) {
    ref <- do.call(stats::stl, c(list(x), args))
    fit <- do.call(engine_as_stats, c(list(x), args))
    out <- ref_stl_from_engine(as.numeric(x), fit, list(list(period = 12)),
                               inner = ref$inner, outer = ref$outer)
    expect_equal(out$trend, as.numeric(ref$time.series[, "trend"]), tolerance = 1e-10)
    expect_equal(out$seasonal[[1]], as.numeric(ref$time.series[, "seasonal"]), tolerance = 1e-10)
  }
})

expect_stl_equal_ref <- function(y, seasons = list(), ..., inner = 2, outer = 0,
                                 tol = NULL, xreg = NULL){
  fit <- stl_engine(y, seasons, ..., xreg = xreg, inner = inner, outer = outer, tol = tol)
  X <- stl_xreg_terms(xreg, length(y))$x
  ref <- ref_stl_from_engine(y, fit, seasons, inner, outer, tol = tol %||% 0, xreg = X)
  expect_equal(fit$trend, ref$trend, tolerance = 1e-10)
  expect_equal(unname(fit$seasonal), ref$seasonal, tolerance = 1e-10)
  expect_equal(fit$weights, ref$weights, tolerance = 1e-10)
  expect_equal(unname(fit$xreg_coefficients), ref$coefficients, tolerance = 1e-10)
  expect_equal(fit$trend + Reduce(`+`, fit$seasonal, numeric(length(y))) +
                 rowSums(fit$xreg) + fit$remainder, y)
  invisible(fit)
}

test_that("Non-seasonal STL matches the reference implementation", {
  set.seed(10)
  y <- cumsum(rnorm(150))
  expect_stl_equal_ref(y)
  expect_stl_equal_ref(y, trend = list(window = 21, degree = 0))
  expect_stl_equal_ref(y, trend = list(window = 9, jump = 1))
  expect_stl_equal_ref(y, trend = list(window = 301))
  expect_stl_equal_ref(y, trend = list(window = 15), inner = 1, outer = 5)
  expect_stl_equal_ref(as.numeric(WWWusage), inner = 1, outer = 15)

  # Without robustness weights, the trend is a single loess smooth
  fit <- stl_engine(y, trend = list(window = 31))
  expect_equal(fit$trend, ref_stless(y, 31, 1, 4), tolerance = 1e-10)
  expect_equal(fit$trend, stl_engine(y, trend = list(window = 31), inner = 1)$trend)
})

test_that("Multiple seasonal STL matches the reference implementation", {
  set.seed(11)
  t <- seq_len(240)
  y <- sin(2 * pi * t / 4) + 2 * cos(2 * pi * t / 12) + t / 50 + rnorm(240, sd = 0.3)
  expect_stl_equal_ref(y, list(list(period = 4, window = 11), list(period = 12, window = 15)))
  expect_stl_equal_ref(y, list(list(period = 4, window = 7, degree = 1),
                               list(period = 12, window = "periodic")), inner = 3)
  expect_stl_equal_ref(y, list(list(period = 4, window = 11), list(period = 12, window = 15)),
                       robust = TRUE, outer = 3)
  expect_stl_equal_ref(y, list(list(period = 3, window = 9), list(period = 4, window = 11),
                               list(period = 12, window = 15)),
                       trend = list(window = 31), lowpass = list(degree = 0))
  # Iterating until convergence, also with non-nested periods
  fit <- expect_stl_equal_ref(y, list(list(period = 12, window = 15), list(period = 4, window = 11)),
                              inner = 100, tol = 1e-6)
  expect_lt(fit$iterations, 100)
  expect_stl_equal_ref(y, list(list(period = 5, window = 11), list(period = 12, window = 15),
                               list(period = 6, window = 7)),
                       inner = 100, tol = 1e-4, robust = TRUE, outer = 2)
})

test_that("STL with regressors matches the reference implementation", {
  set.seed(12)
  t <- seq_len(150)
  X <- cbind(a = rnorm(150), b = t %% 17 == 0, c = cumsum(rnorm(150)))
  y <- sin(2 * pi * t / 4) + 2 * cos(2 * pi * t / 12) + t / 50 +
    drop(X %*% c(1, -2, 0.5)) + rnorm(150, sd = 0.3)
  expect_stl_equal_ref(y, list(list(period = 12, window = 11)), xreg = X)
  expect_stl_equal_ref(y, list(list(period = 12, window = 11)), xreg = X,
                       robust = TRUE, inner = 1, outer = 4)
  expect_stl_equal_ref(y, xreg = X)
  expect_stl_equal_ref(y, list(list(period = 4, window = 11), list(period = 12, window = 15)),
                       xreg = X, inner = 100, tol = 1e-5)
})

test_that("STL with time-varying coefficients matches the reference implementation", {
  set.seed(16)
  n <- 150
  t <- seq_len(n)
  x <- 10 + rnorm(n)
  d <- as.numeric(t %% 17 == 0)
  z <- cumsum(rnorm(n))
  y <- sin(2 * pi * t / 4) + 2 * cos(2 * pi * t / 12) + t / 50 +
    (1 + t / n) * x - 2 * d + 0.5 * z + rnorm(n, sd = 0.3)
  seasons <- list(list(period = 12, window = 11))
  vary <- function(x, ...) list(x = x, ...)
  expect_stl_equal_ref(y, seasons, xreg = list(vary(cbind(x = x), window = 51)))
  expect_stl_equal_ref(y, seasons, xreg = list(vary(cbind(x = x), window = 31, degree = 0)))
  expect_stl_equal_ref(y, seasons, xreg = list(vary(cbind(x = x), window = 41, jump = 1)))
  # Mixed with constant coefficients, and a sparse dummy
  expect_stl_equal_ref(y, seasons,
                       xreg = list(vary(cbind(x = x), window = 51), vary(cbind(z = z)),
                                   vary(cbind(d = d), window = 61)))
  expect_stl_equal_ref(y, seasons, xreg = list(vary(cbind(x = x), window = 51), vary(cbind(z = z))),
                       robust = TRUE, inner = 1, outer = 3)
  expect_stl_equal_ref(y, list(list(period = 4, window = 11), list(period = 12, window = 15)),
                       xreg = list(vary(cbind(x = x), window = 51)), inner = 100, tol = 1e-5)
})

test_that("STL time-varying coefficients are recovered", {
  set.seed(17)
  n <- 480
  t <- seq_len(n)
  beta <- 1 + sin(2 * pi * t / 400)
  seasons <- list(list(period = 12, window = 11))
  for (level in c(0, 20)) {
    x <- level + rnorm(n)
    y <- 0.02 * t + 2 * sin(t / 70) + 2 * sin(2 * pi * t / 12) + beta * x + rnorm(n, sd = 0.3)
    fit <- stl_engine(y, seasons, xreg = list(list(x = cbind(x = x), window = 51)))
    expect_lt(sqrt(mean((fit$xreg_coefficients[, "x"] - beta)^2)), 0.1)
    expect_true(is.na(fit$coefficients[["x"]]))
    expect_equal(fit$xreg[, "x"], x * fit$xreg_coefficients[, "x"])
    expect_equal(fit$trend + fit$seasonal[[1]] + fit$xreg[, "x"] + fit$remainder, y)
  }

  # A constant coefficient is the limit of an infinite window
  x <- rnorm(n)
  y <- 0.02 * t + 2 * sin(2 * pi * t / 12) + 1.5 * x + rnorm(n, sd = 0.3)
  const <- stl_engine(y, seasons, xreg = cbind(x = x))
  wide <- stl_engine(y, seasons, xreg = list(list(x = cbind(x = x), window = 1e6 + 1, degree = 0)))
  expect_equal(unname(wide$xreg_coefficients[, "x"]), rep(const$coefficients[["x"]], n), tolerance = 1e-6)
  expect_equal(wide$trend, const$trend, tolerance = 1e-6)
  expect_equal(const$windows$xreg, c(x = Inf))
  expect_equal(wide$windows$xreg, c(x = 1e6 + 1))

  # A regressor that is constant in some windows (a spike, or a step) has its
  # coefficient shrunk towards the constant coefficient there
  y <- 0.02 * t + 2 * sin(2 * pi * t / 12) + rnorm(n, sd = 0.3)
  spike <- as.numeric(t %in% c(100, 300))
  fit <- stl_engine(y + 5 * spike, seasons,
                    xreg = list(list(x = cbind(d = spike), window = 51, degree = 0)))
  expect_false(anyNA(fit$xreg_coefficients))
  expect_equal(fit$xreg[spike == 0, "d"], numeric(n - 2))
  expect_equal(fit$xreg[spike == 1, "d"], c(5, 5), tolerance = 0.15)
  step <- as.numeric(t >= 240)
  fit <- stl_engine(y + 3 * step, seasons,
                    xreg = list(list(x = cbind(s = step), window = 101)))
  expect_false(anyNA(fit$xreg_coefficients))
  const <- stl_engine(y + 3 * step, seasons, xreg = cbind(s = step))
  expect_lt(max(abs(fit$xreg_coefficients - const$coefficients[["s"]])), 3)
  expect_equal(fit$trend + fit$seasonal[[1]] + fit$xreg[, "s"] + fit$remainder, y + 3 * step)
})

test_that("STL regression is the double residual (Speckman) estimator", {
  set.seed(13)
  n <- 72
  seasons <- list(list(period = 6, window = 7))
  x <- cbind(x1 = rnorm(n), x2 = seq_len(n) %% 5 == 0)
  y <- cumsum(rnorm(n)) + rep(1:6, length.out = n) + drop(x %*% c(2, 3))
  # STL is a linear smoother: its matrix applied to the identity
  smooth <- function(v){
    f <- stl_engine(v, seasons, trend = list(window = 13))
    f$trend + f$seasonal[[1]]
  }
  S <- vapply(seq_len(n), function(i) smooth(replace(numeric(n), i, 1)), numeric(n))
  expect_equal(S %*% y, matrix(smooth(y)), tolerance = 1e-10)
  R <- diag(n) - S
  beta <- solve(crossprod(R %*% x), crossprod(R %*% x, R %*% y))

  fit <- stl_engine(y, seasons, trend = list(window = 13), xreg = x)
  expect_equal(unname(fit$coefficients), unname(drop(beta)), tolerance = 1e-10)
  # The components are those of the series without the regressors' effects
  fit0 <- stl_engine(y - drop(x %*% beta), seasons, trend = list(window = 13))
  expect_equal(fit$trend, fit0$trend, tolerance = 1e-10)
  expect_equal(fit$seasonal, fit0$seasonal, tolerance = 1e-10)
  expect_equal(unname(fit$xreg), unname(sweep(x, 2, drop(beta), `*`)), tolerance = 1e-10)
})

test_that("STL regression recovers coefficients and handles aliasing", {
  set.seed(14)
  n <- 240
  t <- seq_len(n)
  trend <- 10 + 0.05 * t + 3 * sin(t / 40)
  x <- 0.5 * trend + rnorm(n)  # confounded with the trend
  d <- as.numeric(t %% 37 == 0)
  y <- trend + 2 * sin(2 * pi * t / 12) + 1.5 * x - 4 * d + rnorm(n, sd = 0.3)
  seasons <- list(list(period = 12, window = 11))
  fit <- stl_engine(y, seasons, xreg = cbind(x = x, d = d))
  expect_equal(unname(fit$coefficients), c(1.5, -4), tolerance = 0.05)

  # Robust to outliers
  y[100] <- y[100] + 30
  fit <- stl_engine(y, seasons, xreg = cbind(x = x, d = d), robust = TRUE)
  expect_equal(unname(fit$coefficients), c(1.5, -4), tolerance = 0.1)
  expect_equal(fit$weights[100], 0)

  # Linearly dependent regressors are aliased
  fit <- stl_engine(y, seasons, xreg = cbind(x = x, d = d, x2 = 2 * x))
  expect_true(is.na(fit$coefficients[["x2"]]))
  expect_equal(fit$xreg[, "x2"], numeric(n))
})

test_that("Multiple seasonal STL is close to MSTL's sweeps of stats::stl()", {
  set.seed(21)
  n <- 24 * 7 * 6
  t <- seq_len(n)
  y <- 2 * sin(2 * pi * t / 24) + cos(2 * pi * t / 168) + t / 500 + rnorm(n, sd = 0.3)
  # MSTL, as in forecast::mstl(): two sweeps over the periods in increasing
  # order, each seasonal component estimated by stl() of the series with the
  # other components removed
  periods <- c(24, 168)
  windows <- c(11, 15)
  seas <- list(0, 0)
  deseas <- y
  for (sweep in 1:2) for (i in 1:2) {
    deseas <- deseas + seas[[i]]
    fit <- stats::stl(ts(deseas, frequency = periods[i]), windows[i])
    seas[[i]] <- as.numeric(fit$time.series[, "seasonal"])
    deseas <- deseas - seas[[i]]
  }
  trend <- as.numeric(fit$time.series[, "trend"])

  joint <- stl_engine(y, Map(function(p, w) list(period = p, window = w), periods, windows))
  # The components are well identified, so the decompositions are close, but
  # not equal as the components are estimated jointly with the trend
  tol <- 0.05 * sd(y)
  expect_lt(max(abs(joint$trend - trend)), tol)
  expect_lt(max(abs(joint$seasonal[[1]] - seas[[1]])), tol)
  expect_lt(max(abs(joint$seasonal[[2]] - seas[[2]])), tol)
  expect_gt(max(abs(joint$trend - trend)), 0)
})

test_that("Multiple seasonal components are separated and converge", {
  set.seed(15)
  n <- 12 * 4 * 6
  t <- seq_len(n)
  # A weekly-like period 12 containing a daily-like period 4 pattern
  y <- rep(c(3, -1, 0, -2), length.out = n) + rep(c(1:6, 6:1) - 3.5, length.out = n) +
    t / 100 + rnorm(n, sd = 0.2)
  seasons <- list(list(period = 4, window = 11), list(period = 12, window = 15))
  fit <- stl_engine(y, seasons, inner = 1000, tol = 1e-10)
  expect_lt(fit$iterations, 1000)
  # The longer seasonal component has no fixed period 4 pattern
  long <- fit$seasonal[[2]]
  expect_equal(ave(long, (t - 1) %% 4) - mean(long), numeric(n), tolerance = 1e-8)

  # By default at most 3 iterations (fewer if the components stop changing),
  # which is close to convergence when the components are well identified
  default <- stl_engine(y, seasons)
  expect_lte(default$iterations, 3L)
  expect_equal(default$seasonal, fit$seasonal, tolerance = 1e-2)
  # a tolerance without a number of iterations iterates until converged
  tol <- stl_engine(y, seasons, tol = 1e-8)
  expect_gt(tol$iterations, 3L)
  expect_lt(tol$iterations, 100L)
  # and a fixed number of iterations can be given
  expect_equal(stl_engine(y, seasons, inner = 2)$iterations, 2L)
  expect_equal(stl_engine(y, seasons, inner = 5, tol = 0)$iterations, 5L)
  # Robust decompositions use one inner iteration per outer iteration, as
  # stats::stl() does
  expect_equal(stl_engine(y, seasons, robust = TRUE)$iterations, rep(1L, 16))

  # Without seasons, one inner iteration suffices
  expect_equal(stl_engine(y, inner = 5)$iterations, 1L)
  expect_equal(stl_engine(y, inner = 5)$trend, stl_engine(y)$trend)
})

# ---- Engine behaviour ----------------------------------------------------------

test_that("STL engine resolves default windows", {
  # Trend window follows stats::stl() using the longest period
  fit <- stl_engine(as.numeric(nottem), list(list(period = 4, window = 11),
                                             list(period = 12, window = 15)))
  expect_equal(fit$windows$trend, stats::stl(nottem, 15)$win[["t"]])
  expect_equal(fit$windows$lowpass, c(5L, 13L))

  # Non-seasonal series use a tenth of the series, and at least 5
  expect_equal(stl_engine(rnorm(200))$windows$trend, 21)
  expect_equal(stl_engine(rnorm(20))$windows$trend, 5)
})

test_that("STL engine validates inputs", {
  expect_error(stl_engine(c(1, NA, 3)), "missing values")
  expect_error(stl_engine(c(1, Inf, 3)), "infinite values")
  expect_error(stl_engine(c(1, -Inf, 3)), "infinite values")
  expect_error(stl_engine(rnorm(50), xreg = c(Inf, rep(1, 49))), "infinite values")
  expect_error(stl_engine(rnorm(20), list(list(period = 12, window = 7))), "two seasonal periods")
  expect_error(stl_engine(rnorm(50), list(list(period = 1.5, window = 7))), "at least 2")
  expect_error(stl_engine(rnorm(50), list(list(period = 4, window = "weekly"))), "periodic")
  expect_error(stl_engine(rnorm(50), list(list(period = 4))), "window")
  expect_error(stl_engine(rnorm(50), trend = list(degree = 2)), "degree")
  expect_error(stl_engine(rnorm(50), list(list(period = 4, window = 7),
                                          list(period = 4.5, window = 7))), "different period")
  expect_error(stl_engine(rnorm(50), xreg = c(1, NA, rep(1, 48))), "missing values")
  expect_error(stl_engine(rnorm(50), xreg = rnorm(10)), "one row")
  expect_error(stl_engine(rnorm(50), inner = 0), "at least 1")
  expect_error(stl_engine(rnorm(50), xreg = list(list(x = rnorm(50), window = -1))), "positive")
  expect_error(stl_engine(rnorm(50), xreg = list(list(x = rnorm(50), window = 11, degree = 2))), "degree")
})

# ---- STL() model ----------------------------------------------------------------

test_that("Seasonal STL", {
  tsbl_uad <- as_tsibble(USAccDeaths)
  dcmp <- tsbl_uad %>% model(STL(value)) %>% components()
  stats_dcmp <- stats::stl(USAccDeaths, s.window = 11)

  expect_equivalent(
    dcmp$trend,
    unclass(stats_dcmp$time.series[,"trend"])
  )
  expect_equivalent(
    dcmp$season_year,
    unclass(stats_dcmp$time.series[,"seasonal"])
  )
  expect_equivalent(
    dcmp$remainder,
    unclass(stats_dcmp$time.series[,"remainder"])
  )
  expect_equal(
    dcmp$value - dcmp$season_year,
    dcmp$season_adjust
  )
})

test_that("STL passes options through to the decomposition", {
  tsbl_uad <- as_tsibble(USAccDeaths)
  dcmp <- tsbl_uad %>%
    model(STL(value ~ trend(window = 15, degree = 0) + season(window = 9, degree = 1) +
                lowpass(window = 15), robust = TRUE)) %>%
    components()
  ref <- stats::stl(USAccDeaths, s.window = 9, s.degree = 1, t.window = 15,
                    t.degree = 0, l.window = 15, robust = TRUE)
  skip_if_not(stats_stl_median_exact(USAccDeaths, s.window = 9, s.degree = 1, t.window = 15,
                                     t.degree = 0, l.window = 15, inner = 1, outer = 15))
  expect_equivalent(dcmp$trend, unclass(ref$time.series[, "trend"]))
  expect_equivalent(dcmp$season_year, unclass(ref$time.series[, "seasonal"]))

  # stats::stl() style arguments are defaults for the specials
  dcmp2 <- tsbl_uad %>%
    model(STL(value ~ trend(degree = 0) + season(degree = 1), t.window = 15,
              s.window = 9, l.window = 15, robust = TRUE)) %>%
    components()
  expect_equal(dcmp2$trend, dcmp$trend)

  expect_warning(
    tsbl_uad %>% model(STL(value, na.action = na.omit)),
    "Unknown STL argument"
  )
})

test_that("Non-seasonal STL", {
  tsbl_www <- as_tsibble(WWWusage)
  dcmp <- tsbl_www %>% model(STL(value)) %>% components()
  ref <- ref_stless(as.numeric(WWWusage), 11, 1, 2)

  expect_equivalent(dcmp$trend, ref, tolerance = 1e-10)
  expect_equal(dcmp$remainder, dcmp$value - dcmp$trend)
  expect_equal(dcmp$value, dcmp$season_adjust)
})

test_that("Non-seasonal STL respects the trend window (#146)", {
  set.seed(146)
  aus_beer <- tsibble(t = seq_len(100), y = cumsum(rnorm(100)), index = t)
  trend <- function(w){
    aus_beer %>%
      model(STL(y ~ trend(window = w) + season(period = 1))) %>%
      components() %>%
      dplyr::pull(trend)
  }
  expect_false(isTRUE(all.equal(trend(3), trend(33))))
  expect_equivalent(trend(33), ref_stless(aus_beer$y, 33, 1, 4), tolerance = 1e-10)
})

test_that("Multiple seasonality STL", {
  dt <- tsibble(idx = seq_len(100),
                y = rep(1:4, length.out = 100) + rep(1:7, length.out = 100),
                index = idx)
  dcmp <- dt %>% model(STL(y ~ season(4) + season(7))) %>% components()

  expect_equal(
    dcmp$trend,
    rep(6.5, 100),
    tolerance = 0.01
  )
  expect_equal(
    dcmp$remainder,
    rep(0, 100),
    tolerance = 0.01
  )
  expect_equal(
    dcmp$season_4,
    rep(1:4, length.out = 100) - 2.5,
    tolerance = 0.01
  )
  expect_equal(
    dcmp$season_7,
    rep(1:7, length.out = 100) - 4,
    tolerance = 0.01
  )
  expect_equal(
    dcmp$y - dcmp$season_4 - dcmp$season_7,
    dcmp$season_adjust
  ) %>%
    expect_equal(
      dcmp$trend + dcmp$remainder
    )

  # The order of the seasonal specials does not matter
  dcmp2 <- dt %>% model(STL(y ~ season(7) + season(4))) %>% components()
  expect_equal(dcmp2$season_4, dcmp$season_4)
  expect_equal(dcmp2$trend, dcmp$trend)
})

test_that("STL with regressors", {
  tsbl <- as_tsibble(USAccDeaths)
  tsbl$step <- seq_len(nrow(tsbl)) >= 30
  tsbl$x <- rnorm(nrow(tsbl))
  mdl <- tsbl %>% model(STL(value ~ season(window = 11) + step + xreg(x)))
  dcmp <- components(mdl)

  fit <- stl_engine(tsbl$value, list(list(period = 12, window = 11)),
                    xreg = cbind(stepTRUE = tsbl$step, x = tsbl$x))
  expect_equal(dcmp$xreg_stepTRUE, fit$xreg[, "stepTRUE"])
  expect_equal(dcmp$xreg_x, fit$xreg[, "x"])
  expect_equal(dcmp$trend, fit$trend)
  expect_equal(dcmp$value, dcmp$trend + dcmp$season_year + dcmp$xreg_stepTRUE +
                 dcmp$xreg_x + dcmp$remainder)
  expect_equal(dcmp$season_adjust, dcmp$value - dcmp$season_year)
  coefs <- fabletools::tidy(mdl)
  expect_setequal(coefs$term, c("stepTRUE", "x"))
  expect_equal(coefs$estimate[match(names(fit$coefficients), coefs$term)],
               unname(fit$coefficients))

  # The aliases reconstruct the response
  expect_equal(
    rlang::eval_tidy(attr(dcmp, "aliases")$value, dcmp),
    dcmp$value
  )
  expect_equal(
    rlang::eval_tidy(attr(dcmp, "aliases")$season_adjust, dcmp),
    dcmp$season_adjust
  )

  # Time-varying coefficients
  mdl <- tsbl %>% model(STL(value ~ season(window = 11) + step + xreg(x, window = 25, degree = 0)))
  dcmp <- components(mdl)
  fit <- stl_engine(tsbl$value, list(list(period = 12, window = 11)),
                    xreg = list(list(x = cbind(stepTRUE = tsbl$step)),
                                list(x = cbind(x = tsbl$x), window = 25, degree = 0)))
  expect_equal(dcmp$xreg_x, fit$xreg[, "x"])
  expect_equal(dcmp$trend, fit$trend)
  coefs <- fabletools::tidy(mdl)
  expect_true(is.na(coefs$estimate[coefs$term == "x"]))
  expect_false(is.na(coefs$estimate[coefs$term == "stepTRUE"]))
  gl <- fabletools::glance(mdl)
  expect_equal(gl$xreg_x_window, 25)
  expect_equal(gl$xreg_stepTRUE_window, Inf)

  # An explicit intercept is dropped, as the trend gives the level
  dcmp1 <- tsbl %>% model(STL(value ~ season(window = 11) + 1 + x)) %>% components()
  expect_equal(dcmp1$xreg_x, components(tsbl %>% model(STL(value ~ season(window = 11) + x)))$xreg_x)
  expect_equal(nrow(fabletools::tidy(tsbl %>% model(STL(value)))), 0)
})

test_that("Periodic STL decomposition with non-integer period (#155)", {
  y <- sin(2 * pi * seq_len(200) / 10.25)
  tsbl <- tsibble::tsibble(t = seq_along(y), y = y, index = t)

  dcmp <- tsbl %>%
    model(STL(y ~ season(period = 10.25, window = "periodic"))) %>%
    components()
  expect_equal(
    dcmp$season_10.25,
    as.numeric(stats::stl(ts(y, frequency = 10), "periodic")$time.series[, "seasonal"]),
    tolerance = 1e-5
  )
  # Seasonality repeats with the truncated period
  expect_equal(dcmp$season_10.25, rep_len(dcmp$season_10.25[1:10], 200))

  # An infinite window is also periodic
  inf_dcmp <- tsbl %>%
    model(STL(y ~ season(period = 10.25, window = Inf))) %>%
    components()
  expect_equal(inf_dcmp$season_10.25, dcmp$season_10.25)
})

test_that("STL glance shows window sizes", {
  mdl <- as_tsibble(USAccDeaths) %>% model(STL(value))
  stats_dcmp <- stats::stl(USAccDeaths, s.window = 11)
  expect_equal(
    unlist(fabletools::glance(mdl)[c("trend_window", "season_year_window", "lowpass_window")]),
    c(trend_window = stats_dcmp$win[["t"]], season_year_window = 11,
      lowpass_window = stats_dcmp$win[["l"]])
  )

  dt <- tsibble(idx = seq_len(100),
                y = rep(1:4, length.out = 100) + rep(1:7, length.out = 100),
                index = idx)
  out <- dt %>%
    model(STL(y ~ trend(window = 21) + season(4, window = "periodic") + season(7))) %>%
    fabletools::glance()
  expect_equal(out$trend_window, 21)
  expect_equal(out$season_4_window, Inf)
  expect_equal(out$season_7_window, 15)
  expect_equal(out$lowpass_window, 7)

  out <- as_tsibble(WWWusage) %>% model(STL(value)) %>% fabletools::glance()
  expect_equal(out$trend_window, 11)
  expect_equal(out$lowpass_window, NA_real_)
})

test_that("STL uses the iterations argument", {
  tsbl <- tsibble(idx = seq_len(200), y = sin(seq_len(200)^1.5), index = idx)
  dcmp <- function(iterations){
    tsbl %>%
      model(STL(y ~ season(4) + season(7), iterations = iterations)) %>%
      components()
  }
  expect_false(isTRUE(all.equal(dcmp(1)$season_4, dcmp(2)$season_4)))
})

test_that("STL default seasonal windows increase with the period", {
  tsbl <- tsibble(idx = seq_len(200), y = sin(seq_len(200)^1.5), index = idx)
  out <- tsbl %>%
    model(STL(y ~ season(30) + season(4) + season(7))) %>%
    fabletools::glance()
  expect_equal(out$season_4_window, 11)
  expect_equal(out$season_7_window, 15)
  expect_equal(out$season_30_window, 19)
})

test_that("generate() bootstraps non-seasonal STL remainders in blocks of 8", {
  data <- tsibble::tsibble(i = 1:80, y = cumsum(rnorm(80)), index = i)
  fit <- fabletools::model(data, stl = STL(y))
  dcmp <- fabletools::components(fit)

  set.seed(1)
  expect_silent(sim <- fabletools::generate(fit, new_data = data))
  set.seed(1)
  expect_equal(sim$.sim, as.numeric(dcmp$trend + MBB(dcmp$remainder, 8)))
})

test_that("STL rejects infinite values, as stats::stl() does", {
  tsbl <- as_tsibble(USAccDeaths)
  tsbl$value[10] <- 0
  expect_warning(
    fit <- tsbl %>% model(STL(log(value))),
    "infinite values"
  )
  expect_true(fabletools::is_null_model(fit[[1]]))
})

test_that("STL needs more than two periods for seasonality", {
  dcmp <- function(n, formula = value){
    as_tsibble(ts(as.numeric(USAccDeaths)[seq_len(n)], frequency = 12, start = 1973)) %>%
      model(STL({{ formula }})) %>%
      components()
  }
  expect_false("season_year" %in% names(dcmp(23)))
  expect_false("season_year" %in% names(dcmp(24)))
  expect_true("season_year" %in% names(dcmp(25)))

  # Automatically chosen periods are dropped without warning
  expect_warning(dcmp(24), NA)
  expect_warning(dcmp(24, value ~ season(window = "periodic")), NA)

  # but there is a warning if the period was specified
  for (n in c(23, 24)) {
    expect_warning(out <- dcmp(n, value ~ season(12)), "period 12 was not estimated")
    expect_false("season_12" %in% names(out))
  }
  expect_warning(dcmp(24, value ~ season("year")), "period year was not estimated")
  expect_warning(dcmp(25, value ~ season(12)), NA)

  # Only the seasonality with too few observations is dropped
  expect_warning(out <- dcmp(24, value ~ season(4) + season(12)), "period 12 was")
  expect_true("season_4" %in% names(out))
  expect_false("season_12" %in% names(out))

  # Including periods which are an integer up to rounding error
  expect_warning(out <- dcmp(14, value ~ season(49 * (1/49) * 7)), "not estimated")
  expect_length(grep("^season_[0-9]", names(out)), 0)
})

test_that("STL accepts a mixtime time unit as the seasonal period", {
  skip_if_not(fabletools_supports("mixtime::mt_unit"), "fabletools does not support time units")
  tsbl <- as_tsibble(USAccDeaths)
  dcmp <- tsbl %>%
    model(STL(value ~ season(mixtime::cal_gregorian$year(1L)))) %>%
    components()
  expect_equal(dcmp[["season_1 year"]], components(model(tsbl, STL(value)))$season_year)
})

test_that("STL windows can be mixtime durations", {
  skip_if_not(fabletools_supports("mixtime::mixtime"), "fabletools does not support durations")
  tsbl <- as_tsibble(USAccDeaths)
  tsbl$x <- sin(seq_len(nrow(tsbl))^2)
  years <- mixtime::years
  months <- mixtime::months
  windows <- function(formula, ..., data = tsbl){
    fabletools::glance(model(data, STL({{ formula }}, ...)))
  }

  # Trend, low-pass and regressor windows span observations
  out <- windows(value ~ trend(window = years(2L)) + lowpass(window = years(1L)) +
                   xreg(x, window = months(60L)))
  expect_equal(out$trend_window, 25)
  expect_equal(out$lowpass_window, 13)
  expect_equal(out$xreg_x_window, 61)

  # Seasonal windows span cycles of the seasonal period
  expect_equal(windows(value ~ season(window = years(13L)))$season_year_window, 13)
  expect_equal(windows(value ~ season(window = months(156L)))$season_year_window, 13)
  out <- windows(value ~ season(4, window = years(3L)) + season(12, window = years(7L)))
  expect_equal(out$season_4_window, 9)
  expect_equal(out$season_12_window, 7)
  # with at least 3 cycles
  expect_equal(windows(value ~ season(window = months(6L)))$season_year_window, 3)

  # Results are the same as with numbers
  expect_equal(
    components(model(tsbl, STL(value ~ trend(window = years(2L)) + season(window = years(13L)))))$trend,
    components(model(tsbl, STL(value ~ trend(window = 24) + season(window = 13))))$trend
  )

  # stats::stl() style arguments and time units
  out <- windows(value, t.window = years(2L), s.window = years(13L), l.window = years(1L))
  expect_equal(c(out$trend_window, out$season_year_window, out$lowpass_window), c(25, 13, 13))
  year <- mixtime::cal_gregorian$year
  out <- windows(value ~ trend(window = year(2L)) + season(window = year(13L)))
  expect_equal(c(out$trend_window, out$season_year_window), c(25, 13))

  # Daily data with weekly seasonality
  daily <- tsibble::tsibble(day = as.Date("2020-01-01") + 0:199, y = sin((1:200)^2), index = day)
  out <- windows(y ~ trend(window = mixtime::weeks(4L)) + season(window = mixtime::weeks(11L)),
                 data = daily)
  expect_equal(c(out$trend_window, out$season_week_window), c(29, 11))

  # An index without units of time
  int <- tsibble::tsibble(i = 1:60, y = sin((1:60)^2), index = i)
  expect_warning(
    fit <- model(int, STL(y ~ trend(window = years(2L)))),
    "units of time"
  )
  expect_true(fabletools::is_null_model(fit[[1]]))
})

test_that("feat_stl() accepts duration windows", {
  skip_if_not(fabletools_supports("mixtime::mixtime"), "fabletools does not support durations")
  tsbl <- as_tsibble(USAccDeaths)
  expect_equal(
    fabletools::features(tsbl, value, feat_stl, s.window = mixtime::years(7L), t.window = mixtime::years(2L)),
    fabletools::features(tsbl, value, feat_stl, s.window = 7, t.window = 24)
  )
})
