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

test_that("X-13ARIMA-SEATS forecast errors", {
  fit <- tsbl_air %>%
    model(X_13ARIMA_SEATS(value ~ forecast(maxlead = 12)))
  # X-13ARIMA-SEATS may produce more forecasts than maxlead
  h <- nrow(fit[[1]][[1]]$fit$fit$series$ftr)
  expect_equal(nrow(forecast(fit, h = h)), h)
  expect_error(forecast(fit, h = h + 1), "forecast\\(maxlead = ...\\)")

  fit <- tsbl_air %>%
    model(X_13ARIMA_SEATS(value ~ transform(`function` = "sqrt")))
  expect_error(forecast(fit, h = 12), "not yet supported")
})
