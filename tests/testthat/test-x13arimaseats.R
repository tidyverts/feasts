skip_if_not_installed("seasonal")
skip_if(!is.null(safely(seasonal::checkX13)(fail = TRUE)$error))
skip_if(!.Platform$OS.type == "windows" && Sys.info()["sysname"] != "Linux")

tsbl_air <- as_tsibble(AirPassengers)

# The forecast distributions should reproduce X-13ARIMA-SEATS' own intervals
expect_x13_intervals <- function(fit, h) {
  fc <- forecast(fit, h = h)
  x13_fc <- fit[[1]][[1]]$fit$fit$series$fct[seq_len(h),]
  level <- as.numeric(fit[[1]][[1]]$fit$fit$spc$forecast$probability %||% 0.95)
  interval <- hilo(fc[[measured_vars(fc)[1]]], level * 100)
  expect_equal(vctrs::field(interval, "lower"), unname(x13_fc[,"lowerci"]))
  expect_equal(vctrs::field(interval, "upper"), unname(x13_fc[,"upperci"]))
  invisible(fc)
}

test_that("X-13ARIMA-SEATS forecasts with log transformation", {
  # Includes leap year prior adjustment of February (1964 is a leap year)
  fit <- tsbl_air %>%
    model(X_13ARIMA_SEATS(value ~ forecast(maxlead = 48)))
  expect_equal(unname(fit[[1]][[1]]$fit$fit$udg["prioradj"]), "lpyear")
  fc <- expect_x13_intervals(fit, 48)
  expect_s3_class(fc, "fbl_ts")
  expect_equal(nrow(fc), 48)

  # Unaffected by lognormal bias correction and interval probability
  fit <- tsbl_air %>%
    model(X_13ARIMA_SEATS(value ~ forecast(maxlead = 24, lognormal = "yes", probability = 0.8)))
  expect_x13_intervals(fit, 24)
})

test_that("X-13ARIMA-SEATS forecasts with length-of-month adjustment", {
  fit <- tsbl_air %>%
    model(X_13ARIMA_SEATS(
      value ~ transform(`function` = "log", adjust = "lom") + forecast(maxlead = 24),
      defaults = "none"
    ))
  expect_x13_intervals(fit, 24)
})

test_that("X-13ARIMA-SEATS forecasts without transformation", {
  fit <- tsbl_air %>%
    model(X_13ARIMA_SEATS(value ~ transform(`function` = "none") + forecast(maxlead = 24)))
  fc <- expect_x13_intervals(fit, 24)
  expect_equal(fc$.mean, unname(fit[[1]][[1]]$fit$fit$series$fct[1:24,"forecast"]))
})

test_that("X-13ARIMA-SEATS forecasts beyond the saved forecasts", {
  fit <- tsbl_air %>%
    model(X_13ARIMA_SEATS(value ~ forecast(maxlead = 12)))
  # X-13ARIMA-SEATS may produce more forecasts than maxlead
  h <- nrow(fit[[1]][[1]]$fit$fit$series$ftr)
  fc <- forecast(fit, h = h)
  expect_equal(nrow(fc), h)

  # Longer horizons estimate the model again, giving the same forecasts
  fc_long <- forecast(fit, h = h + 24)
  expect_equal(nrow(fc_long), h + 24)
  expect_equal(fc_long$value[seq_len(h)], fc$value)
  x13 <- seasonal::seas(AirPassengers, forecast.maxlead = h + 24, forecast.save = "fct")
  interval <- hilo(fc_long$value, 95)
  expect_equal(vctrs::field(interval, "lower"), as.numeric(x13$series$fct[,"lowerci"]))
  expect_equal(vctrs::field(interval, "upper"), as.numeric(x13$series$fct[,"upperci"]))

  fit <- tsbl_air %>%
    model(X_13ARIMA_SEATS(value ~ transform(`function` = "sqrt")))
  expect_error(forecast(fit, h = 12), "not yet supported")
})

test_that("X-13ARIMA-SEATS with exogenous regressors", {
  set.seed(1)
  # X-13ARIMA-SEATS requires regressors over (at least 3 years of) forecasts
  z <- rnorm(nrow(tsbl_air) + 36)
  train <- tsbl_air %>% mutate(z = z[seq_len(nrow(tsbl_air))])
  future <- new_data(train, 24) %>% mutate(z = z[nrow(tsbl_air) + 1:24])
  z <- ts(z, start = c(1949, 1), frequency = 12)

  for (spc in list(list(), list(x11 = ""))) {
    fml <- if (length(spc)) value ~ xreg(z) + x11() else value ~ xreg(z)
    fit <- train %>% model(X_13ARIMA_SEATS(!!fml))
    x13 <- exec(seasonal::seas, AirPassengers, xreg = z, !!!spc)

    # Future values of the regressors aren't needed to estimate the model
    expect_equal(unname(coef(fit[[1]][[1]]$fit$fit)), unname(coef(x13)))
    expect_equal(components(fit)$season_adjust, as.numeric(seasonal::final(x13)))

    # They are used from new_data to produce forecasts
    x13 <- exec(seasonal::seas, AirPassengers, xreg = z, !!!spc,
                forecast.maxlead = 24, forecast.save = "fct")
    fc <- forecast(fit, future)
    expect_equal(nrow(fc), 24)
    interval <- hilo(fc$value, 95)
    expect_equal(vctrs::field(interval, "lower"), as.numeric(x13$series$fct[1:24,"lowerci"]))
    expect_equal(vctrs::field(interval, "upper"), as.numeric(x13$series$fct[1:24,"upperci"]))
  }

  # Refitting to the same data gives the same model
  refitted <- refit(fit, train)
  coefs <- coef(fit[[1]][[1]]$fit$fit)
  expect_equal(coef(refitted[[1]][[1]]$fit$fit)[names(coefs)], coefs)
  # (with narrower intervals, as fixed coefficients are treated as known)
  expect_equal(median(forecast(refitted, future)$value), median(fc$value))
})

test_that("X-13ARIMA-SEATS refit", {
  fit <- tsbl_air %>%
    model(X_13ARIMA_SEATS(value))
  x13 <- fit[[1]][[1]]$fit$fit
  # Includes an automatically detected outlier in May 1951
  expect_true("ao1951.May" %in% x13$model$regression$variables)

  # Refitting to the same data gives the same model
  refit_x13 <- function(...) refit(fit, ...)[[1]][[1]]$fit$fit
  fixed <- refit_x13(tsbl_air)
  expect_equal(coef(fixed), coef(x13))
  expect_equal(seasonal::final(fixed), seasonal::final(x13))
  expect_equal(coef(refit_x13(tsbl_air, reestimate = TRUE)), coef(x13), tolerance = 1e-5)

  # Outliers outside of the data are removed
  recent <- tsibble::filter_index(tsbl_air, "1953 Jan" ~ .)
  fixed <- refit_x13(recent)
  expect_false("ao1951.May" %in% fixed$model$regression$variables)
  expect_equal(coef(fixed), coef(x13)[names(coef(fixed))])
  reestimated <- refit_x13(recent, reestimate = TRUE)
  expect_equal(names(coef(reestimated)), names(coef(fixed)))
  expect_false(isTRUE(all.equal(coef(reestimated), coef(fixed))))

  dcmp <- components(refit(fit, recent))
  expect_equal(nrow(dcmp), nrow(recent))
  expect_equal(dcmp$value, recent$value)
})

test_that("X-13ARIMA-SEATS outliers within a series", {
  y <- ts(1:48, start = c(2000, 1), frequency = 12)
  vars <- c("td", "ao1999.Dec", "ao2000.Jan", "ls2000.Jan", "ls2000.Feb",
            "tc2003.Dec", "AO2004.Jan", "rp2001.Jan-2002.Jan", "rp2003.Jan-2004.Jan")
  expect_equal(
    x13_outlier_in_span(vars, y),
    c(TRUE, FALSE, TRUE, FALSE, TRUE, TRUE, FALSE, TRUE, FALSE)
  )
  y <- ts(1:20, start = c(2000, 2), frequency = 4)
  expect_equal(
    x13_outlier_in_span(c("ao2000.1", "ao2000.2", "ls2004.4", "ao2005.1", "ao2005.2"), y),
    c(FALSE, TRUE, TRUE, TRUE, FALSE)
  )
})
