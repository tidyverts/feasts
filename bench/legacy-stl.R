legacy_estimate_stl <- function(y, trend.args, season.args, lowpass.args,
                         iterations = 2, ...){
  if(any(is.na(y))){
    abort("STL decomposition does not support series with missing values.")
  }
  deseas <- y
  season.args <- Filter(function(x) x[["period"]] > 1, season.args)
  period <- map_dbl(season.args, function(x) x[["period"]])
  season.args <- map2(season.args, 7 + 4*rank(period, ties.method = "first"),
                      function(x, default_window){
                        x$s.window <- x$s.window %||% default_window
                        x
                      })
  season.args <- season.args[order(period)]
  seas <- set_names(as.list(rep(0, length(season.args))),
                    sprintf("season_%s", names(season.args)%||%map(season.args, function(x) x[["period"]])))
  season_windows <- set_names(rep(NA_real_, length(seas)), sprintf("%s_window", names(seas)))
  trend_window <- lowpass_window <- NA_real_
  if(length(season.args) > 0){
    for (j in seq_len(iterations))
    {
      for (i in seq_along(season.args))
      {
        freq <- season.args[[i]][[1]]
        # stl() truncates non-integer periods when smoothing, but not when
        # averaging periodic seasonality, which misaligns the seasons (#155)
        if(is.character(season.args[[i]]$s.window)) freq <- floor(freq)
        deseas <- ts(deseas + seas[[i]], frequency = freq)
        fit <- eval_tidy(expr(stl(deseas, !!!c(trend.args, season.args[[i]][-1], lowpass.args), ...)))
        seas[[i]] <- as.numeric(fit$time.series[, "seasonal"])
        # stl() uses an arbitrarily large window for periodic seasonality
        season_windows[[i]] <- if(is.character(season.args[[i]]$s.window)) Inf else fit$win[["s"]]
        deseas <- deseas - seas[[i]]
      }
    }
    trend <- fit$time.series[, "trend"]
    trend_window <- fit$win[["t"]]
    lowpass_window <- fit$win[["l"]]
  }
  else{
    trend <- stats::supsmu(seq_along(y), y)$y
  }

  trend <- as.numeric(trend)
  deseas <- as.numeric(deseas)
  structure(
    list2(trend = trend, !!!seas, remainder = deseas - trend, season_adjust = deseas),
    windows = c(trend_window = trend_window, season_windows,
                lowpass_window = lowpass_window)
  )
}
