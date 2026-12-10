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
#' @param lag_max maximum lag at which to calculate the acf. Default is 10*log10(N/m)
#' where N is the number of observations and m the number of series. Will be
#' automatically limited to one less than the number of observations in the series.
#' @param type character string giving the type of ACF to be computed. Allowed
#' values are `"correlation"` (the default) or `"covariance"`. The `"partial"`
#' type of `ACF()` is deprecated, use `PACF()` instead.
#' @param estimator The autocovariance estimator, either the name of an
#' estimator (`"sample"` or `"tapered"`) or an estimator specification
#' created by one of the [`acvf_estimators`] (such as
#' `acvf_sample(demean = FALSE)`). The `"tapered"` estimator is univariate,
#' so it can't be used with `CCF()`.
#' @param na.action function to be called to handle missing values. `na.pass`
#' can be used with the `"sample"` estimator.
#' @param demean `r lifecycle::badge("deprecated")` Use
#' `estimator = acvf_sample(demean = FALSE)` instead.
#' @param tapered `r lifecycle::badge("deprecated")` Use
#' `estimator = "tapered"` instead.
#'
#' @return The `ACF`, `PACF` and `CCF` functions return objects
#' of class "tbl_cf", which is a tsibble containing the correlations computed.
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
#' @seealso [`acvf_estimators`], [`stats::acf()`], [`stats::pacf()`],
#' [`stats::ccf()`]
#'
#' @examplesIf requireNamespace("tsibbledata", quietly = TRUE)
#' library(tsibble)
#' library(tsibbledata)
#' library(dplyr)
#'
#' vic_elec %>% ACF(Temperature)
#'
#' vic_elec %>% ACF(Temperature) %>% autoplot()
#'
#' # Banded and tapered estimates of the autocorrelation
#' vic_elec %>% ACF(Temperature, estimator = "tapered")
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
                estimator = "sample", na.action = na.contiguous,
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
  cf_compute(.data, value, estimator, measure, lag_max, type, na.action, "acf")
}

#' @rdname ACF
#' @examplesIf requireNamespace("tsibbledata", quietly = TRUE)
#' vic_elec %>% PACF(Temperature)
#'
#' vic_elec %>% PACF(Temperature) %>% autoplot()
#'
#' @export
PACF <- function(.data, y, ..., lag_max = NULL, estimator = "sample",
                 na.action = na.contiguous,
                 tapered = lifecycle::deprecated()){
  estimator <- cf_estimator(estimator, tapered, "PACF")
  value <- cf_select(.data, enquos(y, ...), 1L, "PACF")
  cf_compute(.data, value, estimator, "pacf", lag_max, "correlation", na.action, "pacf")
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
                estimator = "sample", na.action = na.contiguous){
  type <- match.arg(type)
  estimator <- cf_estimator(estimator, fn = "CCF")
  check_acvf_multivariate(estimator, 2L)
  value <- cf_select(.data, enquos(y, x, ...), 2L, "CCF")
  cf_compute(.data, value, estimator, "ccf", lag_max, type, na.action, "ccf")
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

# Compute a correlation function (`measure`) for each series of `.data`.
cf_compute <- function(.data, vars, estimator, measure, lag_max, type,
                       na.action, name){
  build_cf(.data, function(...) {
    x <- cf_prepare(list(...), na.action)
    cf_values(x, estimator, measure, lag_max, type)
  }, vars, name)
}

# Combine the selected columns of a series into an n x k numeric matrix and
# handle missing values with `na.action`.
cf_prepare <- function(values, na.action){
  if(!all(map_lgl(values, is.numeric))) {
    abort("The variables used to compute correlation functions must be numeric.")
  }
  x <- na.action(stats::as.ts(do.call(cbind, values)))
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

# The default maximum lag of stats::acf(), stats::pacf() and stats::ccf(),
# limited to one less than the number of observations `n` of the `k` series.
cf_lag_max <- function(lag_max, n, k){
  if(is.null(lag_max)) {
    lag_max <- floor(10 * (log10(n) - log10(k)))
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

# Compute a correlation function for each series of `.data`.
#
# `cf_fn` takes the values of the quosures in `values` (evaluated within each
# series) and returns a list of integer `lag` counts and numeric `value`s.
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
  out[[name]] <- as.numeric(unlist(map(cf, function(x) x[["value"]])))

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
  Gamma <- matrix(1, s, s)
  d <- row(Gamma) - col(Gamma)
  for (i in 1:(s - 1))
    Gamma[d == i | d == (-i)] <- gamma[i + 1]
  # Compute eigenvalue decomposition
  ei <- eigen(Gamma)
  # Shrink eigenvalues
  d <- pmax(ei$values, 20 / length(x))
  # Construct new covariance matrix
  Gamma2 <- ei$vectors %*% diag(d) %*% t(ei$vectors)
  Gamma2 <- Gamma2 / mean(d)
  # Estimate new ACF
  d <- row(Gamma2) - col(Gamma2)
  for (i in 2:s)
    gamma[i] <- mean(Gamma2[d == (i - 1)])

  ############### end of shrinkage
  gamma
}
