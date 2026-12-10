#' (Partial) Autocorrelation and Cross-Correlation Function Estimation
#'
#' The function `ACF` computes an estimate of the autocorrelation function
#' of a (possibly multivariate) tsibble. Function `PACF` computes an estimate
#' of the partial autocorrelation function of a (possibly multivariate) tsibble.
#' Function `CCF` computes the cross-correlation or cross-covariance of two columns
#' from a tsibble.
#'
#' The functions improve the [`stats::acf()`], [`stats::pacf()`] and
#' [`stats::ccf()`] functions. The main differences are that `ACF` does not plot
#' the exact correlation at lag 0 when `type=="correlation"` and
#' the horizontal axes show lags in time units rather than seasonal units.
#'
#' Each function computes its estimates for each series in three steps:
#'
#' 1. The selected column(s) are prepared, and missing values are handled with
#'    `na.action`.
#' 2. The autocovariances (and cross-covariances for `CCF`) are estimated up to
#'    `lag_max` with the `estimator` (see [`acvf_estimators`]). The default
#'    `"sample"` estimator gives the same results as [`stats::acf()`],
#'    [`stats::pacf()`] and [`stats::ccf()`].
#' 3. The autocovariances are converted to the measure computed by the
#'    function: the autocorrelations or autocovariances (`ACF`), the partial
#'    autocorrelations from the Durbin-Levinson recursions (`PACF`), or the
#'    cross-correlations or cross-covariances (`CCF`).
#'
#' Optionally, the uncertainty of the estimates can be quantified with the
#' `uncertainty` argument (see [`cf_uncertainty`]). Analytic methods (such as
#' `cf_bartlett()`) derive the distribution of each estimate from the
#' estimated autocovariances, while resampling methods (such as `cf_lpb()`
#' and `cf_block()`) bootstrap the prepared series and repeat steps 2 and 3
#' for each replicate, so they work with any `estimator`.
#'
#' The `"tapered"` estimator implements the ACF and PACF estimates and plots
#' described in Hyndman (2015), based on the banded and tapered estimates of
#' autocovariance proposed by McMurry and Politis (2010).
#'
#' Note that the argument order of `CCF` is `y, x`, which is the reverse of
#' [`stats::ccf()`]'s `x, y`. As a result, `CCF(data, a, b)` matches
#' `stats::ccf(data$b, data$a)`. The value at lag k estimates the correlation
#' between `x[t+k]` and `y[t]`.
#'
#' The resulting tables from these functions can also be plotted using
#' [`autoplot()`] with the methods provided by the ggtime package.
#'
#' @param .data A tsibble
#' @param y,x The column(s) from the tsibble used to compute the ACF, PACF or
#' CCF.
#' @param ... Deprecated, variables should be passed to `y` (and `x` for `CCF`).
#' @param lag_max maximum lag at which to calculate the acf. The default is the
#' larger of 10*log10(N/k) and two cycles of the longest seasonal period m of
#' the data (2*m), where N is the number of observations and k the number of
#' columns. Only seasonal periods observed at least 4 times (N >= 4*m) with two
#' cycles of at most 1000 lags are used, so half-hourly data shows two weeks of
#' lags if it spans at least four weeks. Will be automatically limited to one
#' less than the number of observations in the series.
#' @param type character string giving the type of ACF to be computed. Allowed
#' values are `"correlation"` (the default) or `"covariance"`. The `"partial"`
#' type of `ACF()` is deprecated, use `PACF()` instead.
#' @param estimator The autocovariance estimator, either the name of an
#' estimator (`"sample"` or `"tapered"`) or an estimator specification
#' created by one of the [`acvf_estimators`] (such as
#' `acvf_sample(demean = FALSE)`). The `"tapered"` estimator is univariate,
#' so it can't be used with `CCF()`.
#' @param uncertainty How the uncertainty of the estimates is quantified, either
#' `NULL` (the default) for no uncertainty, the name of a method
#' (`"bartlett"`, `"lpb"` or `"block"`), or a specification created by one of the
#' [`cf_uncertainty`] methods (such as `cf_block(times = 500)`). Not every method
#' supports every estimator, measure and `type`.
#' @param na.action function to be called to handle missing values. `na.pass`
#' can be used with the `"sample"` estimator.
#' @param demean `r lifecycle::badge("deprecated")` Use
#' `estimator = acvf_sample(demean = FALSE)` instead.
#' @param tapered `r lifecycle::badge("deprecated")` Use
#' `estimator = "tapered"` instead.
#'
#' @return The `ACF`, `PACF` and `CCF` functions return objects
#' of class "tbl_cf", which is a tsibble containing the correlations computed.
#' When `uncertainty` is used, the column of correlations (`acf`, `pacf` or
#' `ccf`) is a distribution vector (from the distributional package) of
#' each estimate, and the point estimates from the data are given in the
#' numeric `.estimate` column that follows it. The intervals of these
#' distributions describe the uncertainty of each estimate, which is separate
#' from the white-noise reference bands. [`autoplot()`] draws these intervals
#' in place of the white-noise bands (see its `bands` argument in the
#' ggtime package).
#'
#' @author Mitchell O'Hara-Wild and Rob J Hyndman
#'
#' @references Hyndman, R.J. (2015). Discussion of "High-dimensional
#' autocovariance matrices and optimal linear prediction". \emph{Electronic
#' Journal of Statistics}, 9, 792-796.
#'
#' McMurry, T. L., & Politis, D. N. (2010). Banded and tapered estimates for
#' autocovariance matrices and the linear process bootstrap. \emph{Journal of
#' Time Series Analysis}, 31(6), 471-482.
#'
#' @seealso [`acvf_estimators`], [`cf_uncertainty`], [`stats::acf()`], [`stats::pacf()`],
#' [`stats::ccf()`]
#'
#' @examplesIf requireNamespace("tsibbledata", quietly = TRUE)
#' library(tsibble)
#' library(tsibbledata)
#' library(dplyr)
#' library(ggtime)
#'
#' vic_elec %>% ACF(Temperature)
#'
#' vic_elec %>% ACF(Temperature) %>% autoplot()
#'
#' # Banded and tapered estimates of the autocorrelation
#' aus_production %>% ACF(Beer, estimator = "tapered")
#'
#' # Uncertainty of the estimates from Bartlett's formula
#' aus_production %>% ACF(Beer, uncertainty = "bartlett")
#'
#' @importFrom tibble tibble
#' @importFrom stats as.ts frequency
#' @importFrom utils tail
#' @importFrom fabletools get_frequencies
#'
#' @rdname ACF
#' @export
ACF <- function(.data, y, ..., lag_max = NULL,
                type = c("correlation", "covariance", "partial"),
                estimator = "sample", uncertainty = NULL,
                na.action = na.contiguous,
                demean = lifecycle::deprecated(),
                tapered = lifecycle::deprecated()){
  type <- match.arg(type)
  measure <- "acf"
  if(type == "partial") {
    lifecycle::deprecate_warn(
      "0.5.1", I("`ACF(type = \"partial\")`"), "PACF()"
    )
    measure <- "pacf"
    type <- "correlation"
  }
  estimator <- cf_estimator(estimator, tapered, "ACF")
  if(lifecycle::is_present(demean)) {
    lifecycle::deprecate_soft(
      "0.5.1", "ACF(demean)",
      details = "Please use `estimator = acvf_sample(demean = )` instead."
    )
    if(identical(estimator$name, "sample")) {
      estimator <- acvf_sample(demean = demean)
    }
  }
  value <- cf_select(.data, enquos(y, ...), 1L, "ACF")
  cf_compute(.data, value, estimator, measure, lag_max, type, na.action, "acf",
             uncertainty)
}

#' @rdname ACF
#' @examplesIf requireNamespace("tsibbledata", quietly = TRUE)
#' vic_elec %>% PACF(Temperature)
#'
#' vic_elec %>% PACF(Temperature) %>% autoplot()
#'
#' @export
PACF <- function(.data, y, ..., lag_max = NULL, estimator = "sample",
                 uncertainty = NULL, na.action = na.contiguous,
                 tapered = lifecycle::deprecated()){
  estimator <- cf_estimator(estimator, tapered, "PACF")
  value <- cf_select(.data, enquos(y, ...), 1L, "PACF")
  cf_compute(.data, value, estimator, "pacf", lag_max, "correlation",
             na.action, "pacf", uncertainty)
}

#' @rdname ACF
#' @examplesIf requireNamespace("tsibbledata", quietly = TRUE)
#' global_economy %>%
#'   filter(Country == "Australia") %>%
#'   CCF(GDP, Population)
#'
#' global_economy %>%
#'   filter(Country == "Australia") %>%
#'   CCF(GDP, Population) %>%
#'   autoplot()
#'
#' @export
CCF <- function(.data, y, x, ..., lag_max = NULL,
                type = c("correlation", "covariance"),
                estimator = "sample", uncertainty = NULL,
                na.action = na.contiguous){
  type <- match.arg(type)
  estimator <- cf_estimator(estimator, fn = "CCF")
  check_acvf_multivariate(estimator, 2L)
  value <- cf_select(.data, enquos(y, x, ...), 2L, "CCF")
  cf_compute(.data, value, estimator, "ccf", lag_max, type, na.action, "ccf",
             uncertainty)
}

# Resolve the `estimator` of a *CF() function, including the deprecated
# `tapered` argument.
cf_estimator <- function(estimator, tapered = lifecycle::deprecated(), fn,
                         call = caller_env()){
  user_env <- caller_env(2)
  if(lifecycle::is_present(tapered)) {
    lifecycle::deprecate_warn(
      "0.5.1", paste0(fn, "(tapered)"), paste0(fn, "(estimator = 'tapered')"),
      env = asNamespace("feasts"), user_env = user_env
    )
    if(isTRUE(tapered)) estimator <- "tapered"
  }
  resolve_spec(estimator, prefix = "acvf_", class = "acvf_estimator",
               arg = "estimator", call = call)
}

# Select the `n` columns used by a *CF() function (`fn`) from the quosures
# `vars` (y, x, ...), defaulting to the first measured variables of `.data`.
cf_select <- function(.data, vars, n, fn){
  user_env <- caller_env(2)
  dots <- vars[-seq_len(n)]
  if(length(dots) > 0) {
    lifecycle::deprecate_warn(
      "0.2.2", paste0(fn, "(...)"),
      details = sprintf(
        "%s variables should be passed to the %s. If multiple variables are to be used, specify them using `vars(...)`.",
        fn, if(n == 1) "`y` argument" else "`y` and `x` arguments"
      ),
      env = asNamespace("feasts"), user_env = user_env
    )
  }
  vars <- Filter(negate(quo_is_missing), vars)
  if(length(vars) == 0){
    mv <- measured_vars(.data)
    if(length(mv) < n){
      abort(if(n == 1) sprintf("There are no variables to compute the %s.", fn)
            else sprintf("%s requires two columns to be specified.", fn))
    }
    inform(if(n == 1) {
      sprintf("Response variable not specified, automatically selected `var = %s`", mv[1])
    } else {
      sprintf("Response variable not specified, automatically selected `%s` and `%s`", mv[1], mv[2])
    })
    vars <- syms(mv[seq_len(n)])
  }
  if(length(vars) > n){
    names <- map_chr(vars[seq_len(n)], as_name)
    warn(if(n == 1) {
      sprintf("%s currently only supports one column, `%s` will be used.", fn, names)
    } else {
      sprintf("%s currently only supports two columns, `%s` and `%s` will be used.",
              fn, names[1], names[2])
    })
  }
  if(length(vars) < n){
    abort(sprintf("%s requires two columns to be specified.", fn))
  }
  vars[seq_len(n)]
}

# Compute a correlation function (`measure`) for each series of `.data`, with
# the uncertainty of the estimates quantified by `uncertainty` (if not NULL).
cf_compute <- function(.data, vars, estimator, measure, lag_max, type,
                       na.action, name, uncertainty = NULL,
                       call = caller_env()){
  uncertainty <- cf_uncertainty_spec(uncertainty, estimator, measure, type,
                                     call = call)
  period <- if(identical(uncertainty$kind, "resample")) cf_period(.data) else 1
  periods <- if(is.null(lag_max)) cf_periods(.data) else numeric()
  build_cf(.data, function(...) {
    x <- cf_prepare(list(...), na.action)
    # Resolved once, so the lags of resampled series match those of the data.
    lag_max <- cf_lag_max(lag_max, nrow(x), ncol(x), periods)
    out <- cf_values(x, estimator, measure, lag_max, type)
    if(!is.null(uncertainty)) {
      out <- cf_add_uncertainty(out, x, uncertainty, estimator, measure,
                                lag_max, type, period)
    }
    out
  }, vars, name)
}

# The smallest seasonal period of `.data` (1 if it has none, or it can't be
# determined), which is passed to resampling uncertainty methods.
cf_period <- function(.data){
  period <- tryCatch(
    fabletools::get_frequencies(NULL, .data, .auto = "smallest"),
    error = function(e) 1
  )
  period <- suppressWarnings(as.numeric(period)[1])
  if(is.na(period) || period < 1) 1 else period
}

# The seasonal periods of `.data` (in observations), which are used to choose
# the default `lag_max`. Empty if it has none, or they can't be determined
# (e.g. an irregular index, whose periods are infinite).
cf_periods <- function(.data){
  periods <- tryCatch(
    suppressWarnings(as.numeric(
      fabletools::get_frequencies(NULL, .data, .auto = "all")
    )),
    error = function(e) numeric()
  )
  periods[!is.na(periods) & is.finite(periods) & periods > 1]
}

# Combine the selected columns of a series into an n x k numeric matrix and
# handle missing values with `na.action`.
cf_prepare <- function(values, na.action){
  if(!all(map_lgl(values, is.numeric))) {
    abort("The variables used to compute correlation functions must be numeric.")
  }
  # A single variable stays a vector, as `na.contiguous()` on a matrix checks
  # each row with `apply()`, which is slow for long series.
  x <- if(length(values) == 1) values[[1]] else do.call(cbind, values)
  x <- na.action(stats::as.ts(x))
  matrix(as.numeric(x), ncol = length(values))
}

# The numeric core of ACF(), PACF() and CCF().
#
# Computes the correlation function `measure` ("acf", "pacf" or "ccf") of the
# numeric matrix `x` (n x k, with k = 2 columns `y, x` for "ccf") from the
# autocovariances estimated by `estimator`. Returns a list of the integer
# `lag`s and numeric `value`s, along with the estimated autocovariance array
# `acvf` (of dimension `[lag_max + 1, k, k]` for lags 0 to `lag_max`, where
# `acvf[h + 1, i, j]` estimates cov(x[t+h, i], x[t, j])).
cf_values <- function(x, estimator, measure = c("acf", "pacf", "ccf"),
                      lag_max = NULL, type = c("correlation", "covariance")){
  measure <- match.arg(measure)
  type <- match.arg(type)
  acvf <- cf_acvf(x, estimator, lag_max, measure)
  out <- acvf_measure(acvf, measure, type)
  out$acvf <- acvf
  out
}

# Estimate the autocovariance array of the numeric matrix `x` with `estimator`.
cf_acvf <- function(x, estimator, lag_max = NULL, measure = "acf"){
  x <- as.matrix(x)
  estimator <- resolve_spec(estimator, prefix = "acvf_", class = "acvf_estimator",
                            arg = "estimator")
  k <- ncol(x)
  check_acvf_multivariate(estimator, k)
  lag_max <- cf_lag_max(lag_max, nrow(x), k)
  acvf <- estimator$estimate(x, lag_max)
  if(!identical(as.integer(dim(acvf)), c(lag_max + 1L, k, k))) {
    abort(sprintf(
      "The `%s` estimator must return an autocovariance array of dimension [lag_max + 1, %i, %i].",
      estimator$name, k, k
    ))
  }
  acvf
}

# The maximum lag, limited to one less than the number of observations `n` of
# the `k` series. The default is that of stats::acf(), stats::pacf() and
# stats::ccf(), extended to two cycles of the longest seasonal period in
# `periods` that is observed at least 4 times (so the ACF at the last lag uses
# at least half of the data) and whose two cycles span at most 1000 lags (as
# in forecast::Acf(), which uses two cycles of the longest seasonal period).
cf_lag_max <- function(lag_max, n, k, periods = numeric()){
  if(is.null(lag_max)) {
    lag_max <- floor(10 * (log10(n) - log10(k)))
    periods <- periods[n >= 4 * periods & 2 * periods <= 1000]
    if(length(periods)) {
      lag_max <- max(lag_max, ceiling(2 * max(periods)))
    }
  }
  lag_max <- as.integer(min(lag_max, n - 1L))
  if(is.na(lag_max) || lag_max < 0) {
    abort("`lag_max` must be at least 0.")
  }
  lag_max
}

# Convert an autocovariance array into a correlation function `measure`.
acvf_measure <- function(acvf, measure, type){
  lag_max <- dim(acvf)[1] - 1L
  switch(measure,
    acf = {
      value <- acvf[-1, 1, 1]
      if(type == "correlation") value <- value / acvf[1, 1, 1]
      list(lag = seq_len(lag_max), value = value)
    },
    pacf = list(
      lag = seq_len(lag_max),
      value = durbin_levinson(acvf[, 1, 1])
    ),
    ccf = {
      # Columns are (y, x), and the value at lag h is cov(x[t+h], y[t]).
      value <- c(rev(acvf[-1, 1, 2]), acvf[, 2, 1])
      if(type == "correlation") value <- value / sqrt(acvf[1, 1, 1] * acvf[1, 2, 2])
      list(lag = seq.int(-lag_max, lag_max), value = value)
    }
  )
}

# Partial autocorrelations at lags 1 to length(acvf) - 1 from the
# autocovariances `acvf` at lags 0, 1, ..., using the Durbin-Levinson
# recursions.
# Modified from http://faculty.washington.edu/dbp/s519/R-code/LD-recursions.R
durbin_levinson <- function(acvf){
  lag_max <- length(acvf) - 1L
  pacf <- numeric(lag_max)
  if(lag_max < 1) return(pacf)
  phis <- acvf[2] / acvf[1]
  pacf[1] <- phis
  pev <- acvf[1] * (1 - phis^2)
  for(k in seq_len(lag_max - 1L) + 1L) {
    # kth order pacf (reflection coefficient)
    phi_k <- (acvf[k + 1] - sum(phis * acvf[k:2])) / pev
    phis <- c(phis - phi_k * rev(phis), phi_k)
    pacf[k] <- phi_k
    pev <- pev * (1 - phi_k^2)
  }
  pacf
}

check_acvf_multivariate <- function(estimator, k, call = caller_env()){
  if(k > 1 && !estimator$multivariate) {
    abort(sprintf(
      "The `%s` estimator only supports univariate series, so it can't be used to compute cross-correlations.",
      estimator$name
    ), call = call)
  }
}

# Resolve a specification object of class `class`, which is either given
# directly or by name as a string, which is created with the constructor
# `<prefix><name>()` exported from feasts (e.g. "tapered" -> acvf_tapered()).
resolve_spec <- function(x, prefix, class, arg = caller_arg(x),
                         call = caller_env()){
  if(inherits(x, class)) return(x)
  available <- getNamespaceExports(asNamespace("feasts"))
  available <- sort(sub(prefix, "", available[startsWith(available, prefix)], fixed = TRUE))
  if(is_string(x)) {
    if(!x %in% available) {
      abort(c(
        sprintf("Unknown `%s` \"%s\".", arg, x),
        i = sprintf("Available options are: %s.",
                    paste0("\"", available, "\"", collapse = ", "))
      ), call = call)
    }
    spec <- get(paste0(prefix, x), envir = asNamespace("feasts"))()
    if(!inherits(spec, class)) {
      abort(sprintf("`%s%s()` must return a <%s> object.", prefix, x, class),
            call = call)
    }
    return(spec)
  }
  abort(c(
    sprintf("`%s` must be a string or a <%s> object, not %s.",
            arg, class, paste0("<", class(x)[1], ">")),
    i = sprintf("Use one of %s, or the name of one of them.",
                paste0("`", prefix, available, "()`", collapse = ", "))
  ), call = call)
}

#' Autocovariance estimators
#'
#' These functions create specifications of the autocovariance estimator used
#' by [`ACF()`], [`PACF()`] and [`CCF()`]. They are passed to the `estimator`
#' argument of these functions, and do not themselves compute any
#' autocovariances. Estimators can also be given by name, where
#' `estimator = "sample"` is the same as `estimator = acvf_sample()`.
#'
#' `acvf_sample()` is the usual sample autocovariance (and cross-covariance)
#' estimator, as computed by [`stats::acf()`] with `type = "covariance"`.
#'
#' `acvf_tapered()` gives the banded and tapered estimates of the
#' autocovariance proposed by McMurry and Politis (2010), with the
#' shrinkage towards white noise described in Hyndman (2015). It only
#' supports univariate series, so it can't be used with [`CCF()`].
#'
#' @param demean Should the series be centred about its mean before computing
#' the autocovariances?
#'
#' @return An estimator specification of class `acvf_estimator`.
#'
#' @references Hyndman, R.J. (2015). Discussion of "High-dimensional
#' autocovariance matrices and optimal linear prediction". \emph{Electronic
#' Journal of Statistics}, 9, 792-796.
#'
#' McMurry, T. L., & Politis, D. N. (2010). Banded and tapered estimates for
#' autocovariance matrices and the linear process bootstrap. \emph{Journal of
#' Time Series Analysis}, 31(6), 471-482.
#'
#' @seealso [`ACF()`]
#'
#' @examplesIf requireNamespace("tsibbledata", quietly = TRUE)
#' library(tsibbledata)
#'
#' acvf_tapered()
#'
#' aus_production %>% ACF(Beer, estimator = acvf_sample(demean = FALSE))
#' aus_production %>% PACF(Beer, estimator = acvf_tapered())
#' aus_production %>% PACF(Beer, estimator = "tapered")
#'
#' @name acvf_estimators
NULL

#' @rdname acvf_estimators
#' @export
acvf_sample <- function(demean = TRUE){
  new_acvf_estimator("sample", function(x, lag_max) {
    stats::acf(x, lag.max = lag_max, type = "covariance", plot = FALSE,
               na.action = stats::na.pass, demean = demean)$acf
  }, multivariate = TRUE)
}

#' @rdname acvf_estimators
#' @export
acvf_tapered <- function(){
  new_acvf_estimator("tapered", function(x, lag_max) {
    x <- as.numeric(x)
    # tacf() estimates autocorrelations, which are scaled by the (demeaned)
    # sample variance to give autocovariances.
    c0 <- sum((x - mean(x))^2) / length(x)
    acvf <- tacf(x)[seq_len(lag_max + 1L)] * c0
    acvf[1] <- c0
    array(acvf, dim = c(lag_max + 1L, 1L, 1L))
  }, multivariate = FALSE)
}

# An autocovariance estimator `name`, where `estimate(x, lag_max)` returns the
# autocovariance array (dimension `[lag_max + 1, k, k]`) of the n x k numeric
# matrix `x`. Estimators which aren't `multivariate` only support k = 1.
new_acvf_estimator <- function(name, estimate, multivariate = FALSE){
  structure(
    list(name = name, estimate = estimate, multivariate = multivariate),
    class = "acvf_estimator"
  )
}

#' @export
print.acvf_estimator <- function(x, ...){
  cat(sprintf("<acvf estimator: %s>\n", x$name))
  invisible(x)
}

#' Uncertainty of correlation function estimates
#'
#' These functions create specifications of how the uncertainty of the
#' estimates from [`ACF()`], [`PACF()`] and [`CCF()`] is quantified. They are
#' passed to the `uncertainty` argument of these functions, and can also be
#' given by name, where `uncertainty = "bartlett"` is the same as
#' `uncertainty = cf_bartlett()`. The correlation column of the result is then
#' a distribution vector (from the distributional package) of each estimate,
#' with the point estimates in the numeric `.estimate` column.
#'
#' `cf_bartlett()` gives normal distributions centred on the estimates, with
#' standard errors from large-sample approximations. For `ACF()`, the
#' standard error at lag \eqn{k} is from Bartlett's (1946) formula assuming the
#' series is a moving average process of order \eqn{k-1},
#' \eqn{\sqrt{(1 + 2\sum_{j=1}^{k-1} r_j^2) / n}}{sqrt((1 + 2 sum_{j<k} r_j^2) / n)},
#' as used by `plot(acf(x), ci.type = "ma")`. For `PACF()`, the standard error
#' is \eqn{1/\sqrt{n}}{1/sqrt(n)} (Quenouille, 1949). For `CCF()`, the
#' variance of the cross-correlations is from Bartlett (1955) assuming that the
#' two series are uncorrelated,
#' \eqn{\frac{1}{n}\sum_{j=-L}^{L} \rho_{xx}(j) \rho_{yy}(j)}{(1/n) sum_{j=-L}^{L} r_xx(j) r_yy(j)},
#' truncated at the maximum lag \eqn{L}. This is \eqn{1/n} if either series
#' is white noise, but is larger for autocorrelated series, which is the usual
#' reason to prewhiten the series before computing their cross-correlations.
#' Here \eqn{n} is the number of observations after handling missing values.
#' `cf_bartlett()` only supports the `"sample"` estimator and
#' `type = "correlation"`.
#'
#' The resampling methods, `cf_lpb()` and `cf_block()`, simulate `times`
#' bootstrap replicates of the series and re-estimate the correlations of
#' each replicate with the same estimator and lags, giving a
#' [`distributional::dist_sample()`] of the estimates at each lag. The `i`th
#' value of every lag's sample is from the same replicate, so the joint
#' distribution of the estimates across lags is kept (e.g. for simultaneous
#' intervals). Random numbers are drawn from R's random number generator, so
#' use [`set.seed()`] for reproducible results. Note that the bootstrap
#' distributions are not necessarily centred on the estimates.
#'
#' `cf_lpb()` is the linear process bootstrap of McMurry and Politis (2010),
#' as used by `forecast::taperedacf()` (Hyndman, 2015). The demeaned series
#' is whitened with the Cholesky factor of the \eqn{n \times n}{n x n}
#' autocorrelation matrix from the banded and tapered estimator (see
#' [`acvf_tapered()`]), and the whitened values are resampled with replacement
#' and recoloured. It only supports univariate series, so it can't be used
#' with `CCF()`. The decomposition of the \eqn{n \times n}{n x n} matrix takes
#' \eqn{O(n^3)}{O(n^3)} time and \eqn{O(n^2)}{O(n^2)} memory, as does each
#' replicate's estimate with the `"tapered"` estimator, so it is slow for long
#' series (a warning is given for series longer than 2000 observations),
#' where `cf_block()` is a faster alternative.
#'
#' `cf_block()` is the moving block bootstrap (Künsch, 1989). Each replicate
#' joins randomly chosen blocks of `block_size` consecutive observations
#' (rows, so the two series of `CCF()` are resampled together and their
#' cross-correlation is kept), truncated to the length of the series. The
#' default block size is the larger of the smallest seasonal period of the
#' data (from its time interval, such as 12 for monthly data) and
#' \eqn{\lceil n^{1/3} \rceil}{ceiling(n^(1/3))}, so that blocks keep the
#' dependence within a seasonal cycle. It works with any estimator and
#' measure. Since blocks are joined at random, the correlations of resampled
#' series are biased towards zero at lags near or beyond the block size, so a
#' larger `block_size` may be needed for strongly dependent series.
#'
#' @param times The number of bootstrap replicates.
#' @param block_size The number of consecutive observations in each block.
#' The default (`NULL`) is the larger of the smallest seasonal period of the
#' data and the cube root of the number of observations (rounded up).
#'
#' @return An uncertainty specification of class `cf_uncertainty`.
#'
#' @references Bartlett, M. S. (1946). On the theoretical specification and
#' sampling properties of autocorrelated time-series. \emph{Supplement to the
#' Journal of the Royal Statistical Society}, 8(1), 27-41.
#'
#' Bartlett, M. S. (1955). \emph{An Introduction to Stochastic Processes}.
#' Cambridge University Press.
#'
#' Quenouille, M. H. (1949). Approximate tests of correlation in time-series.
#' \emph{Journal of the Royal Statistical Society: Series B}, 11(1), 68-84.
#'
#' McMurry, T. L., & Politis, D. N. (2010). Banded and tapered estimates for
#' autocovariance matrices and the linear process bootstrap. \emph{Journal of
#' Time Series Analysis}, 31(6), 471-482.
#'
#' Hyndman, R.J. (2015). Discussion of "High-dimensional
#' autocovariance matrices and optimal linear prediction". \emph{Electronic
#' Journal of Statistics}, 9, 792-796.
#'
#' Künsch, H. R. (1989). The jackknife and the bootstrap for general
#' stationary observations. \emph{The Annals of Statistics}, 17(3), 1217-1241.
#'
#' @seealso [`ACF()`], [`acvf_estimators`]
#'
#' @examplesIf requireNamespace("tsibbledata", quietly = TRUE)
#' library(tsibbledata)
#'
#' aus_production %>% ACF(Beer, uncertainty = cf_bartlett())
#' aus_production %>% PACF(Beer, uncertainty = "bartlett")
#'
#' # Linear process bootstrap of the tapered estimates
#' aus_production %>%
#'   ACF(Beer, estimator = "tapered", uncertainty = cf_lpb(times = 20))
#'
#' # Moving block bootstrap of the cross-correlations
#' aus_production %>%
#'   CCF(Beer, Tobacco, uncertainty = cf_block(times = 50, block_size = 8))
#'
#' @name cf_uncertainty
NULL

#' @rdname cf_uncertainty
#' @export
cf_bartlett <- function(){
  new_cf_uncertainty("bartlett", "analytic", function(x, values, measure, type){
    n <- nrow(x)
    se <- switch(measure,
      acf = sqrt(cumsum(c(1, 2 * values$value^2))[seq_along(values$value)] / n),
      pacf = rep(1 / sqrt(n), length(values$value)),
      ccf = {
        acvf <- values$acvf
        rho_y <- acvf[, 1, 1] / acvf[1, 1, 1]
        rho_x <- acvf[, 2, 2] / acvf[1, 2, 2]
        variance <- (1 + 2 * sum(rho_y[-1] * rho_x[-1])) / n
        rep(sqrt(max(variance, 0)), length(values$value))
      }
    )
    distributional::dist_normal(values$value, se)
  }, estimators = "sample", types = "correlation")
}

#' @rdname cf_uncertainty
#' @export
cf_lpb <- function(times = 100){
  times <- check_times(times)
  new_cf_uncertainty("lpb", "resample", function(x, times, period = 1){
    y <- x[, 1]
    n <- length(y)
    if(n > 2000) {
      warn(c(
        sprintf("The linear process bootstrap of %i observations may be slow and use a lot of memory, as it decomposes an %i x %i matrix.", n, n, n),
        i = "`cf_block()` is a faster alternative for long series."
      ))
    }
    # As forecast:::lpb(), using the tapered autocorrelations of forecast::wacf()
    mean_y <- mean(y)
    y <- y - mean_y
    gamma <- tacf(y)
    gamma[1] <- 1
    L <- t(chol(stats::toeplitz(gamma)))
    W <- forwardsolve(L, y)
    sims <- L %*% matrix(sample(W, n * times, replace = TRUE), nrow = n, ncol = times) + mean_y
    lapply(seq_len(times), function(i) sims[, i, drop = FALSE])
  }, measures = c("acf", "pacf"), times = times)
}

#' @rdname cf_uncertainty
#' @export
cf_block <- function(times = 1000, block_size = NULL){
  times <- check_times(times)
  if(!is.null(block_size) &&
     (!is.numeric(block_size) || length(block_size) != 1 ||
      is.na(block_size) || block_size < 1)) {
    abort("`block_size` must be a positive number or `NULL`.")
  }
  new_cf_uncertainty("block", "resample", function(x, times, period = 1){
    n <- nrow(x)
    size <- block_size %||% max(round(period), ceiling(n^(1/3)))
    size <- as.integer(min(round(size), n))
    n_blocks <- ceiling(n / size)
    offset <- rep(seq_len(size) - 1L, n_blocks)[seq_len(n)]
    lapply(seq_len(times), function(i) {
      start <- sample.int(n - size + 1L, n_blocks, replace = TRUE)
      x[rep(start, each = size)[seq_len(n)] + offset, , drop = FALSE]
    })
  }, times = times)
}

check_times <- function(times, call = caller_env()){
  if(!is.numeric(times) || length(times) != 1 || is.na(times) || times < 1 ||
     times != round(times)) {
    abort("`times` must be a positive whole number.", call = call)
  }
  as.integer(times)
}

# An uncertainty method `name` of `kind`:
#
# * "resample" methods have `fn(x, times, period = 1)`, which returns a list of
#   `times` bootstrap replicates of the n x k numeric matrix `x` (each also an
#   n x k matrix). `period` is the smallest seasonal period of the data.
#   The correlation functions of each replicate are computed with the same
#   estimator, measure and lags as the data.
# * "analytic" methods have `fn(x, values, measure, type)`, which returns a
#   distribution vector of the estimates in `values` (from `cf_values()`,
#   including the autocovariance array `acvf`) of the matrix `x`.
#
# `estimators` are the names of the supported estimators (NULL for any), and
# `measures` and `types` the supported measures and types.
new_cf_uncertainty <- function(name, kind = c("resample", "analytic"), fn,
                               estimators = NULL,
                               measures = c("acf", "pacf", "ccf"),
                               types = c("correlation", "covariance"),
                               times = NULL){
  kind <- match.arg(kind)
  structure(
    list(name = name, kind = kind, fn = fn, estimators = estimators,
         measures = measures, types = types, times = times),
    class = "cf_uncertainty"
  )
}

#' @export
print.cf_uncertainty <- function(x, ...){
  cat(sprintf("<cf uncertainty: %s>\n", x$name))
  invisible(x)
}

# Resolve the `uncertainty` of a *CF() function, and check that it supports
# the `estimator`, `measure` and `type`.
cf_uncertainty_spec <- function(uncertainty, estimator, measure, type,
                                call = caller_env()){
  if(is.null(uncertainty)) return(NULL)
  uncertainty <- resolve_spec(uncertainty, prefix = "cf_",
                              class = "cf_uncertainty", arg = "uncertainty",
                              call = call)
  method <- sprintf("The `%s` uncertainty method", uncertainty$name)
  if(!measure %in% uncertainty$measures) {
    fn <- c(acf = "ACF()", pacf = "PACF()", ccf = "CCF()")[[measure]]
    abort(if(measure == "ccf") {
      sprintf("%s only supports univariate series, so it can't be used with `%s`.",
              method, fn)
    } else {
      sprintf("%s can't be used with `%s`.", method, fn)
    }, call = call)
  }
  if(!is.null(uncertainty$estimators) &&
     !estimator$name %in% uncertainty$estimators) {
    abort(c(
      sprintf("%s doesn't support the `%s` estimator.", method, estimator$name),
      i = sprintf("It supports the %s estimator%s. Resampling methods support any estimator.",
                  paste0("`", uncertainty$estimators, "`", collapse = ", "),
                  if(length(uncertainty$estimators) > 1) "s" else "")
    ), call = call)
  }
  if(!type %in% uncertainty$types) {
    abort(sprintf(
      "%s only supports %s.", method,
      paste0("`type = \"", uncertainty$types, "\"`", collapse = " or ")
    ), call = call)
  }
  uncertainty
}

# Add the uncertainty of the estimates `values` (from `cf_values()`) of the
# numeric matrix `x`, replacing the values with their distributions and
# keeping the point estimates in `estimate`.
cf_add_uncertainty <- function(values, x, uncertainty, estimator, measure,
                               lag_max, type, period = 1){
  dist <- switch(uncertainty$kind,
    analytic = uncertainty$fn(x, values, measure, type),
    resample = {
      replicates <- uncertainty$fn(x, uncertainty$times, period = period)
      sims <- map(replicates, function(xb) {
        cf_values(xb, estimator, measure, lag_max, type)$value
      })
      if(!all(lengths(sims) == length(values$value))) {
        abort(sprintf(
          "The `%s` uncertainty method gave replicates with different lags to the data.",
          uncertainty$name
        ))
      }
      # One row per lag, and one column per replicate.
      sims <- matrix(unlist(sims), nrow = length(values$value))
      if(nrow(sims) == 0) {
        distributional::dist_degenerate(numeric())
      } else {
        distributional::dist_sample(
          lapply(seq_len(nrow(sims)), function(i) sims[i, ])
        )
      }
    }
  )
  values$estimate <- values$value
  values$value <- dist
  values
}

# Compute a correlation function for each series of `.data`.
#
# `cf_fn` takes the values of the quosures in `values` (evaluated within each
# series) and returns a list of integer `lag` counts and `value`s (numeric, or
# distributions with the numeric point `estimate`s).
# The result is a tsibble indexed by lag, with the values in column `name`.
#' @importFrom stats na.contiguous
build_cf <- function(.data, cf_fn, values, name){
  check_gaps(.data)
  regular <- is_regular(.data)
  if(!regular){
    warn("Provided data has an irregular interval, results should be treated with caution. Computing ACF by observation.")
  }

  keys <- as_tibble(key_data(.data))
  rows <- keys[[".rows"]]
  keys <- keys[setdiff(names(keys), ".rows")]
  data <- as_tibble(.data)

  cf <- map(rows, function(i){
    series <- vctrs::vec_slice(data, i)
    exec(cf_fn, !!!map(values, eval_tidy, data = series))
  })
  n_lags <- map_int(cf, function(x) length(x[["lag"]]))
  # Series of different lengths have different lags, so lags are counted per
  # series and converted to durations (e.g. months) in one step.
  lag <- lag_duration(
    as.integer(unlist(map(cf, function(x) x[["lag"]]))), rep.int(seq_along(rows), n_lags),
    series_chronons(.data, rows, regular)
  )

  out <- vctrs::vec_slice(keys, rep.int(seq_along(rows), n_lags))
  out[["lag"]] <- lag
  value <- map(cf, function(x) x[["value"]])
  out[[name]] <- if(length(value) > 0) vctrs::vec_c(!!!value) else numeric()
  if(any(map_lgl(cf, function(x) !is.null(x[["estimate"]])))) {
    out[[".estimate"]] <- as.numeric(unlist(map(cf, function(x) x[["estimate"]])))
  }

  # The lags of each series are ordered and unique, so the tsibble is built
  # without the (slow) validation of its index.
  ends <- cumsum(n_lags)
  key_rows <- keys
  key_rows[[".rows"]] <- vctrs::new_list_of(
    map2(ends - n_lags + 1L, ends, seq2), ptype = integer()
  )
  tsbl <- tsibble::build_tsibble(
    out, key = !!key_vars(.data), key_data = key_rows, index = "lag",
    ordered = TRUE, interval = tsibble::interval_pull(lag), validate = FALSE
  )

  keys[[".len"]] <- as.numeric(lengths(rows))
  new_tsibble(tsbl, num_obs = keys, class = "tbl_cf")
}

# The time between observations of each series (in key order), e.g. 1 month for
# a monthly series, as a list of distinct chronons with the one used by each
# series. Lags are in observations when the data is irregular.
series_chronons <- function(.data, rows, regular){
  n <- length(rows)
  if(!regular) {
    return(list(units = list(mixtime::mt_unit(1L)), id = rep.int(1L, n)))
  }
  index <- .data[[index_var(.data)]]
  # Only mixtime indices have units that differ between series
  if(!mixtime::is_mixtime(index)) {
    chronon <- mixtime::chronon_glb(mixtime::as_mixtime(index))
    return(list(units = list(chronon), id = rep.int(1L, n)))
  }
  chronons <- map(rows, function(i) mixtime::chronon_glb(index[i]))
  # Chronons are S7 objects, which are compared by their printed form
  label <- map_chr(chronons, function(x) paste(format(x), collapse = " "))
  first <- !duplicated(label)
  list(units = chronons[first], id = match(label, label[first]))
}

# Durations of `lag` counts (one per row), in the unit of each row's series.
# `series` gives the series of each row, and `chronons` its time unit.
lag_duration <- function(lag, series, chronons){
  unit <- chronons$id[series]
  if(length(chronons$units) == 1L){
    return(mixtime::duration(lag, chronon = !!chronons$units[[1]]))
  }
  rows <- map(seq_along(chronons$units), function(u) which(unit == u))
  pieces <- map2(rows, chronons$units, function(r, u) {
    mixtime::duration(lag[r], chronon = !!u)
  })
  vctrs::vec_c(!!!pieces)[order(unlist(rows))]
}

tacf <- function(x) {
  acf <- as.numeric(acf(x, plot=FALSE, lag.max=length(x)-1)$acf)
  # Taper estimates
  s <- seq_along(acf)
  upper <- 2 * sqrt(log(length(x), 10) / length(x))
  ac <- abs(acf)
  # Find l: ac < upper for 5 consecutive lags
  j <- (ac < upper)
  l <- 0
  k <- 1
  N <- length(j) - 4
  while (l < 1 && k <= N) {
    if (all(j[k:(k + 4)])) {
      l <- k
    } else {
      k <- k + 1
    }
  }
  sl <- s / l
  k <- numeric(length(sl))
  k[sl <= 1] <- 1
  k[sl > 1 & sl <= 2] <- 2 - sl[sl > 1 & sl <= 2]

  acf <- acf * k
  # End of Tapering

  # Now do some shrinkage towards white noise using eigenvalues
  # Construct covariance matrix
  gamma <- acf
  s <- length(gamma)
  Gamma <- stats::toeplitz(gamma)
  diag(Gamma) <- 1
  # Compute eigenvalue decomposition
  ei <- eigen(Gamma, symmetric = TRUE)
  # Shrink eigenvalues
  d <- pmax(ei$values, 20 / length(x))
  # Construct new covariance matrix
  Gamma2 <- (ei$vectors * rep(d, each = s)) %*% t(ei$vectors)
  Gamma2 <- Gamma2 / mean(d)
  # Estimate new ACF from the mean of each (lower) diagonal
  for (i in seq_len(s - 1L))
    gamma[i + 1L] <- mean(Gamma2[cbind((i + 1L):s, seq_len(s - i))])

  ############### end of shrinkage
  gamma
}
