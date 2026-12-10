globalVariables("self")

specials_stl <- fabletools::new_specials(
  trend = function(window, degree, jump){
    args <- as.list(environment())
    args <- args[!map_lgl(args, rlang::is_missing)]

    if(is.numeric(args$window) && isFALSE(is.finite(args$window)) && sign(args$window) == 1){
      args$window <- NROW(self$data) + 1e7
    }
    if(length(args) > 0){
      set_names(args, paste0("t.", names(args)))
    }
  },
  season = function(period = NULL, window = NULL, degree, jump){
    args <- as.list(environment())
    args <- args[!map_lgl(args, rlang::is_missing)]
    args <- args[names(args)!="period"]

    if(is.numeric(args$window) && isFALSE(is.finite(args$window))){
      if(sign(args$window) == 1){
        args$window <- "periodic"
      }
    }
    args <- set_names(args, paste0("s.", names(args)))

    nm <- period
    period <- get_frequencies(period, self$data, .auto = "all")
    if(is.null(names(period))) names(period) <- nm
    # STL needs more than two periods to estimate seasonality
    keep <- NROW(self$data) > 2 * stl_round_period(period)
    # Only warn about requested periods, not those chosen from the data
    if(!is.null(nm) && !all(keep)){
      rlang::warn(sprintf(
        "Seasonality with period %s was not estimated, as it needs more than two periods of data (the series has %i observations).",
        paste(names(period)[!keep], collapse = ", "), NROW(self$data)
      ))
    }
    period <- period[keep]
    if(!is.null(period)){
      map(period, function(.x) c(period = .x, args))
    }
  },
  lowpass = function(window, degree, jump){
    args <- as.list(environment())
    args <- args[!map_lgl(args, rlang::is_missing)]

    if(is.numeric(args$window) && isFALSE(is.finite(args$window)) && sign(args$window) == 1){
      args$window <- NROW(self$data) + 1e7
    }
    if(length(args) > 0){
      set_names(args, paste0("l.", names(args)))
    }
  },
  xreg = function(..., window = NULL, degree = NULL, jump = NULL){
    # Regressors are coded with an intercept (e.g. treatment contrasts for
    # factors), which is then dropped as the trend gives the level of the series
    model_matrix <- fabletools::special_xreg()
    environment(model_matrix) <- environment()
    x <- model_matrix(...)
    x <- x[, colnames(x) != "(Intercept)", drop = FALSE]
    if (NCOL(x) > 0) {
      list(x = x, window = window, degree = degree, jump = jump)
    }
  },

  .required_specials = c("trend", "season", "lowpass")
)

# Windows given as mixtime durations (or time units) are converted to a number
# of observations of the tsibble `data`, or for seasonal windows, a number of
# seasonal cycles of `period` observations. Other windows are unchanged.
stl_window <- function(window, data, period = 1){
  if (inherits(window, "mixtime::mt_unit")) {
    window <- mixtime::duration(1L, chronon = !!window)
  }
  if (!mixtime::is_mixtime(window)) return(window)
  if (length(window) != 1L || !mixtime::time_is_duration(window)) {
    abort("A mixtime window must be a single duration, such as `mixtime::years(2L)`.")
  }
  if (!fabletools_supports("mixtime::mixtime")) {
    abort("Duration windows require the development version of fabletools, otherwise use a number.")
  }
  n <- if (!is.null(data)) get_frequencies(window, data)
  if (length(n) != 1L || !is.finite(n) || n <= 0) {
    abort("Windows can only be positive durations for a time index with units of time, otherwise use a number.")
  }
  # The smallest loess window is 3
  max(3, round(n / period))
}

# Whether fabletools can convert mixtime objects of `class` with
# get_frequencies(), which needs the development version of fabletools.
fabletools_supports <- function(class){
  !is.null(utils::getS3method("get_frequencies", class, optional = TRUE,
                              envir = asNamespace("fabletools")))
}

estimate_stl <- function(y, trend.args, season.args, lowpass.args, xreg = NULL,
                         iterations = NULL, robust = FALSE,
                         inner = NULL, outer = NULL, tol = NULL,
                         .tsbl = NULL, ...){
  # stats::stl() style arguments (e.g. `t.window`) give defaults for the specials
  dots <- list(...)
  stl_args <- paste0(rep(c("s.", "t.", "l."), each = 3), c("window", "degree", "jump"))
  if (length(bad <- setdiff(names2(dots), stl_args)) > 0 || any(names2(dots) == "")) {
    abort(sprintf("Unknown STL argument(s): %s.", paste0("`", bad, "`", collapse = ", ")))
  }
  component_args <- function(args, prefix){
    args <- Filter(Negate(is.null), args)
    args <- c(args[startsWith(names2(args), prefix)],
              dots[startsWith(names2(dots), prefix)])
    args <- args[!duplicated(names(args))]
    set_names(args, substring(names(args), 3L))
  }

  inner <- inner %||% iterations

  season.args <- Filter(function(x) x[["period"]] > 1, season.args)
  period <- map_dbl(season.args, function(x) x[["period"]])
  season.args <- map2(season.args, 7 + 4*rank(period, ties.method = "first"),
                      function(x, default_window){
                        x <- c(list(period = x[["period"]]), component_args(x, "s."))
                        x$window <- stl_window(x$window %||% default_window, .tsbl,
                                               period = stl_round_period(x$period))
                        x
                      })
  names(season.args) <- sprintf("season_%s", names(season.args) %||% period)

  # Windows of observations (unlike seasonal windows, which count cycles)
  as_observations <- function(args){
    args$window <- stl_window(args$window, .tsbl)
    args
  }

  fit <- stl_engine(
    y, seasons = season.args,
    trend = as_observations(component_args(trend.args, "t.")),
    lowpass = as_observations(component_args(lowpass.args, "l.")),
    xreg = lapply(xreg, as_observations), robust = robust, inner = inner, outer = outer, tol = tol
  )

  seas <- fit$seasonal
  effects <- as.list(as.data.frame(fit$xreg))
  names(effects) <- sprintf("xreg_%s", names(effects))
  windows <- fit$windows
  xreg_windows <- set_names(as.double(windows$xreg), sprintf("xreg_%s_window", names(windows$xreg)))
  season_windows <- set_names(windows$seasonal, sprintf("%s_window", names(seas)))
  lowpass_window <- if (length(seas) > 0) as.double(windows$lowpass[[length(seas)]]) else NA_real_
  deseas <- y - Reduce(`+`, seas, 0)
  structure(
    list2(trend = fit$trend, !!!seas, !!!effects, remainder = fit$remainder,
          season_adjust = deseas),
    windows = c(trend_window = as.double(windows$trend), season_windows,
                lowpass_window = lowpass_window, xreg_windows),
    coefficients = fit$coefficients,
    iterations = fit$iterations
  )
}

train_stl <- function(.data, formula, specials, iterations = NULL, ...){
  stopifnot(is_tsibble(.data))

  y <- .data[[measured_vars(.data)]]

  trend.args <- specials$trend[[1]]
  season.args <- unlist(specials$season, recursive = FALSE)
  season.args <- Filter(function(x) x[["period"]] > 1, season.args)
  lowpass.args <- specials$lowpass[[1]]
  xreg <- Filter(Negate(is.null), specials$xreg)

  dcmp <- estimate_stl(y, trend.args, season.args, lowpass.args, xreg = xreg,
                       iterations = iterations, .tsbl = .data, ...)
  decomposition <- .data %>%
    mutate(!!!dcmp)

  seas_cols <- sprintf("season_%s", names(season.args)%||%map(season.args, function(x) x[["period"]]))
  seasonalities <- lapply(season.args, function(x){
    x["base"] <- 0
    x[c("period", "base")]
  })
  names(seasonalities) <- seas_cols
  xreg_cols <- grep("^xreg_", names(dcmp), value = TRUE)

  add_terms <- function(x) reduce(syms(x), function(x, y) call2("+", x, y))
  aliases <- list2(
    !!measured_vars(.data) := add_terms(c("trend", seas_cols, xreg_cols, "remainder")),
    season_adjust = add_terms(c("trend", xreg_cols, "remainder"))
  )

  structure(
    list(decomposition = decomposition,
         response = measured_vars(.data), method = "STL",
         seasons = seasonalities, aliases = aliases,
         windows = attr(dcmp, "windows"),
         coefficients = attr(dcmp, "coefficients"),
         iterations = attr(dcmp, "iterations")
    ),
    class = "stl_decomposition"
  )
}

#' @importFrom fabletools components as_dable
#' @export
components.stl_decomposition <- function(object, ...){
  as_dable(object[["decomposition"]], response = !!sym(object[["response"]]),
           method = object[["method"]], seasons = object[["seasons"]],
           aliases = object[["aliases"]])
}

#' @param x A fitted STL decomposition.
#'
#' @section Window sizes:
#'
#' `glance()` returns the loess window sizes used by the decomposition,
#' including any defaults which were chosen automatically. It gives a one row
#' [`tibble::tibble()`] with columns:
#' \describe{
#'   \item{trend_window}{The window used to estimate the trend.}
#'   \item{`season_*_window`}{The window used for each seasonal component. This
#'   is `Inf` for periodic (fixed) seasonality.}
#'   \item{lowpass_window}{The window used for the low-pass filter.}
#'   \item{`xreg_*_window`}{The window used for the coefficient of each
#'   regressor. This is `Inf` for a constant coefficient.}
#' }
#' With multiple seasonal components, the low-pass window is that used for the
#' seasonal component with the longest period. Non-seasonal series have no
#' low-pass filter, so the low-pass window is `NA`.
#'
#' @rdname STL
#' @order 2
#' @importFrom fabletools glance
#'
#' @export
glance.stl_decomposition <- function(x, ...){
  tibble(!!!x[["windows"]])
}

#' @section Regression coefficients:
#'
#' `tidy()` returns the estimated coefficients of the regressors included in
#' the decomposition, as a [`tibble::tibble()`] with columns `term` and
#' `estimate`, and one row for each regressor. Coefficients of regressors that
#' are linearly dependent on others (after removing their trend and seasonal
#' components) are `NA`, as are time-varying coefficients (whose effects are
#' components of the decomposition).
#'
#' @rdname STL
#' @order 3
#' @importFrom fabletools tidy
#'
#' @export
tidy.stl_decomposition <- function(x, ...){
  coef <- x[["coefficients"]] %||% double()
  tibble(term = names(coef) %||% character(), estimate = unname(coef))
}

#' @export
fitted.stl_decomposition <- function(object, ...) {
  object[["decomposition"]][[object[["response"]]]] - residuals(object)
}

#' @importFrom stats residuals
#' @export
residuals.stl_decomposition <- function(object, ...) {
  object[["decomposition"]][["remainder"]]
}

MBB <- function (x, window_size) {
  bx <- array(0, (floor(length(x)/window_size) + 2) * window_size)
  for (i in 1:(floor(length(x)/window_size) + 2)) {
    c <- sample(1:(length(x) - window_size + 1), 1)
    bx[((i - 1) * window_size + 1):(i * window_size)] <- x[c:(c + window_size - 1)]
  }
  start_from <- sample(0:(window_size - 1), 1) + 1
  bx[start_from:(start_from + length(x) - 1)]
}

#' @param new_data For `generate()`, a tsibble containing the time points to
#'   simulate, created by [fabletools::generate()].
#' @param specials (passed by [fabletools::generate()]).
#'
#' @section Bootstrapping:
#'
#' `generate()` produces new data with the same structure by resampling the
#' remainder using a moving block bootstrap (Bergmeir, Hyndman and Benitez,
#' 2016), with blocks of two cycles of the longest seasonal period (or up to 8
#' observations for non-seasonal series). It can only generate within sample,
#' and any generated data out of the trained sample will produce `NA`
#' simulations.
#'
#' @rdname STL
#' @order 4
#' @importFrom fabletools generate
#'
#' @export
generate.stl_decomposition <- function(x, new_data, specials = NULL, ...){
  dcmp <- x$decomposition

  # Match new_data index with dcmp index
  pos <- vec_match(new_data[[index_var(new_data)]], dcmp[[index_var(dcmp)]])

  if(!(".innov" %in% names(new_data))){
    # Block bootstrap for each replicate
    kr <- tsibble::key_rows(new_data)

    # Get default bootstrap params
    periods <- vapply(x$seasons, `[[`, double(1L), "period")
    block_size <- if (length(periods) > 0) {
      2 * max(periods)
    } else {
      min(8, floor(NROW(dcmp) / 2))
    }

    # Block bootstrap
    innov <- lapply(seq_along(kr), function(...) MBB(dcmp[["remainder"]], block_size))
    innov <- mapply(function(i, e) e[pos[i]], kr, innov, SIMPLIFY = FALSE)
    new_data$.innov <- vec_c(!!!innov)
  }

  dcmp <- as_tibble(dcmp)[pos,]
  dcmp$remainder <- new_data$.innov

  new_data[[".sim"]] <- as.numeric(eval_tidy(x$aliases[[x$response]], dcmp))
  new_data[[".innov"]] <- NULL
  new_data
}

#' @importFrom fabletools model_sum
#' @export
model_sum.stl_decomposition <- function(x){
  "STL"
}

#' Multiple seasonal decomposition by Loess
#'
#' Decompose a time series into trend, any number of seasonal components, the
#' effects of any regressors, and remainder using STL (Cleveland et al., 1990).
#'
#' Each iteration of STL's inner loop estimates every seasonal component in
#' turn (in order of increasing period) from the series with the trend and all
#' other seasonal components removed, and then smooths the seasonally adjusted
#' series to estimate the trend. With a single seasonal component this is
#' identical to [stats::stl()], and with no seasonal components the trend is
#' estimated with loess. Robustness iterations reweight observations based on
#' the remainder of the full decomposition.
#'
#' With multiple seasonal components, the seasonal components and trend are
#' estimated jointly by backfitting, which takes at most three inner loop
#' iterations by default (or one per robustness iteration if `robust = TRUE`),
#' rather than STL's two. More iterations are not necessarily better. A
#' seasonal component with a long period, such as yearly seasonality observed
#' for only a few years, can be closely approximated by the trend and the other
#' seasonal components, so it is poorly determined by the data, and iterating
#' to convergence moves it along directions the data cannot identify. This is
#' slow and gives worse estimates, as it does for any backfitted model, so
#' stopping early acts as a regularisation. Where the components are well
#' identified, three iterations are as accurate as iterating to convergence
#' (see *Differences from MSTL*). Use `iterations` or `tol` to iterate
#' further.
#'
#' A longer seasonal period can represent any fixed pattern that it shares
#' with a shorter one (a weekly pattern can contain a daily pattern), so just
#' as the low-pass filter removes the trend from each seasonal component, these
#' shared patterns (those with period equal to the greatest common divisor of
#' the two periods) are removed from the longer period's seasonal component.
#' This makes the decomposition unique: a pattern that repeats in every cycle
#' of a shorter period belongs to that period's seasonal component.
#'
#' Regressors (given with `xreg()`, or as terms outside of the specials) are
#' estimated jointly with the trend and seasonal components by double residual
#' regression (Speckman, 1988). With the robustness weights fixed, STL is a
#' linear smoother, so it decomposes both the series and each regressor, and
#' the coefficients are estimated by (robustness weighted) regression of the
#' series' remainder on the regressors' remainders. The trend and seasonal
#' components are those of the series with the regressors' effects removed,
#' and each regressor's effect is a component of the decomposition, which is
#' kept in the seasonally adjusted series. An intercept is not estimated, as
#' the trend represents the level of the series. The coefficients are given by
#' `tidy()` (see the Regression coefficients section).
#'
#' Regressors have constant coefficients by default. With a finite `window`
#' in `xreg()`, their coefficients instead vary smoothly over time: each
#' regressor's effect is \eqn{x_t \beta(t)}, where \eqn{\beta(t)} is
#' estimated by loess (as a varying coefficient, Cleveland, Grosse and Shyu,
#' 1991) of the series' remainder on the regressor's remainder, with the same
#' tricube and robustness weights as STL's other smoothers. A constant
#' coefficient is the limit of an infinite window. As the coefficient is
#' estimated from the regressor's variation about its own trend and
#' seasonality, it is poorly determined where the regressor varies little
#' (such as long after a step change), so there each local fit is shrunk
#' towards the constant coefficient. The trend and seasonal components are
#' those of the series with the regressors' effects removed.
#'
#' The decomposition differs from [stats::stl()] in two respects. Periodic
#' (fixed) seasonality is estimated within each iteration as the average of
#' each cycle-subseries, rather than by averaging the seasonal component after
#' the decomposition. The median absolute remainder used for the robustness
#' weights is computed exactly, which [stats::stl()] occasionally fails to do.
#'
#' @section Differences from MSTL:
#' With multiple seasonal components, this is not the MSTL algorithm of
#' Bandara, Hyndman and Bergmeir (2025), as implemented by `forecast::mstl()`
#' (and by earlier versions of this function). MSTL fits [stats::stl()] to each
#' seasonal period in turn, in order of increasing period, for a fixed number
#' of sweeps (2 by default), adding back each seasonal component before it is
#' re-estimated. This function instead:
#'
#' \itemize{
#'   \item estimates the trend and every seasonal component within each
#'   iteration of one STL inner loop, rather than separately in each call to
#'   [stats::stl()]. MSTL's trend is that of the last call, which uses a trend
#'   window and low-pass filter chosen for the last period alone, while each
#'   seasonal component was estimated against a trend with a different
#'   window. Here every component is estimated from the series with the trend
#'   and all other components removed, using one trend window (by default that
#'   of the longest period);
#'   \item takes at most three inner iterations by default, stopping earlier
#'   if no component changes by more than `tol`. Where the components are well
#'   identified (such as seasonality with short periods) this is the converged
#'   decomposition, which MSTL's two sweeps are not;
#'   \item removes from each seasonal component any fixed pattern it shares
#'   with a shorter period (see Details), rather than relying on the order of
#'   estimation alone to prevent a longer period from absorbing a shorter one;
#'   \item estimates the robustness weights once from the residuals of the
#'   whole decomposition, rather than separately in each call to
#'   [stats::stl()]. With `robust = TRUE` it takes one inner iteration per
#'   robustness iteration, as [stats::stl()] does;
#'   \item does not interpolate missing values or transform the series
#'   (MSTL's `na.interp()` and Box-Cox transformation), so missing values give
#'   an error, and a transformation is applied in the model formula, as in
#'   `STL(log(y))`;
#'   \item estimates the trend of a series without seasonality with loess
#'   (with a window of a tenth of the series) instead of `stats::supsmu()`.
#' }
#'
#' MSTL's default seasonal windows (11 for the shortest period, then 15, 19,
#' ...) and its omission of periods without more than two cycles of data
#' are unchanged.
#'
#' The choice of iterations was assessed by simulation, using the data
#' generating processes of Bandara et al. (2025): daily series with weekly and
#' yearly seasonality, and hourly series with daily and weekly (and in one
#' study also yearly) seasonality, with deterministic or stochastic
#' seasonality and a quadratic or stochastic trend. Compared with MSTL, the
#' root mean square error of the estimated trend and seasonal components from
#' the true ones was:
#'
#' \itemize{
#'   \item 5-7% lower overall with deterministic (periodic) seasonality,
#'   including about 15% lower for the trend;
#'   \item within 1% with stochastic seasonality, where iterating to
#'   convergence was instead 7-11% worse than MSTL (and much slower);
#'   \item 20-40% lower for robust decompositions of series with outliers.
#' }
#'
#' Decompositions therefore agree closely with MSTL for seasonal components
#' that are well identified, but can differ in the trend and the longest
#' seasonal periods. The simulations are in
#' `bench/stl-multiple-seasonality.R`.
#'
#' @inheritParams classical_decomposition
#' @param iterations Number of inner loop iterations, in which the seasonal
#' components and trend are each re-estimated. Defaults to 2, or 1 if `robust
#' = TRUE` (as in [stats::stl()]). With multiple seasonal components the
#' default is instead at most 3 (or 1 if `robust = TRUE`), stopping earlier if
#' the components stop changing (see `tol`).
#' @param ... Other arguments for the decomposition: `robust` (logical) to use
#' robustness weights, `outer` for the number of robustness iterations, `tol`
#' to iterate the inner loop until no component changes by more than `tol`
#' relative to its range (0.001 by default with multiple seasonal components;
#' `iterations` is then the maximum number of iterations, or 100 if not
#' given), and
#' [stats::stl()] style arguments (such as `s.window` or `t.degree`), which give
#' defaults for the `season()`, `trend()` and `lowpass()` specials. Unused by
#' `glance()`, `tidy()` and `generate()`.
#'
#' @return A [`fabletools::dable()`] containing the decomposed trend, seasonality
#' and remainder from the STL decomposition.
#'
#' @section Specials:
#'
#' Windows can be given as a number, or as a mixtime duration or time unit
#' (such as `mixtime::years(2L)`) for series with a time index, which is
#' converted into a number depending on what the window spans. The `trend()`,
#' `lowpass()` and `xreg()` windows span observations, so two years is 24
#' observations of monthly data. The `season()` window instead spans seasonal
#' cycles (it smooths each season, such as every January, over the years), so
#' it is divided by the seasonal period: for annual seasonality, a window of
#' eleven years is 11. Either is rounded to a whole number of at least 3 (and
#' increased to be odd). The `jump` arguments must be numbers.
#'
#' \subsection{trend}{
#' The `trend` special is used to specify the trend extraction parameters.
#' \preformatted{
#' trend(window, degree, jump)
#' }
#'
#' \tabular{ll}{
#'   `window` \tab The span (in observations) of the loess window, which should be odd. If NULL, the default, nextodd(ceiling((1.5*period) / (1-(1.5/s.window)))), is taken using the longest seasonal period. Non-seasonal series default to a tenth of the series length (at least 5).\cr
#'   `degree` \tab The degree of locally-fitted polynomial. Should be zero or one. \cr
#'   `jump`   \tab Integers at least one to increase speed of the respective smoother. Linear interpolation happens between every `jump`th value.
#' }
#' }
#'
#' \subsection{season}{
#' The `season` special is used to specify the season extraction parameters.
#' \preformatted{
#' season(period = NULL, window = NULL, degree, jump)
#' }
#'
#' \tabular{ll}{
#'   `period` \tab The periodic nature of the seasonality. This can be either a number indicating the number of observations in each seasonal period, text to indicate the duration of the seasonal period (for example, annual seasonality would be "1 year"), or a mixtime duration or time unit (such as `mixtime::years(1L)` or `mixtime::cal_gregorian$year(1L)`). Seasonality is only estimated if the series has more than two periods of observations, with a warning if a specified period is dropped for this reason.\cr
#'   `window` \tab The span (in seasonal cycles) of the loess window, which should be odd. If the `window` is set to `"periodic"` or `Inf`, the seasonal pattern will be fixed (non-integer periods are rounded down for this). The window size should be odd and at least 7, according to Cleveland et al. The default (NULL) will choose an appropriate default, for a dataset with one seasonal pattern this would be 11, the second larger seasonal window would be 15, then 19, 23, ... onwards.\cr
#'   `degree` \tab The degree of locally-fitted polynomial. Should be zero or one. \cr
#'   `jump`   \tab Integers at least one to increase speed of the respective smoother. Linear interpolation happens between every `jump`th value.
#' }
#' }
#'
#' \subsection{lowpass}{
#' The `lowpass` special is used to specify the low-pass filter parameters.
#' \preformatted{
#' lowpass(window, degree, jump)
#' }
#'
#' \tabular{ll}{
#'   `window` \tab The span (in lags) of the loess window of the low-pass filter used for each subseries. Defaults to the smallest odd integer greater than or equal to the seasonal `period` which is recommended since it prevents competition between the trend and seasonal components. If not an odd integer its given value is increased to the next odd one. \cr
#'   `degree` \tab The degree of locally-fitted polynomial. Must be zero or one. \cr
#'   `jump`   \tab Integers at least one to increase speed of the respective smoother. Linear interpolation happens between every `jump`th value.
#' }
#' }
#'
#' \subsection{xreg}{
#' The `xreg` special is used to include regressors, whose effects are
#' estimated jointly with the trend and seasonal components. Terms outside of
#' the other specials are also treated as regressors.
#' \preformatted{
#' xreg(..., window = NULL, degree = NULL, jump = NULL)
#' }
#'
#' \tabular{ll}{
#'   `...` \tab Bare expressions for the regressors, as for [stats::model.matrix()]. The effect of each column of the model matrix is the component `xreg_<column>`. \cr
#'   `window` \tab The span (in lags) of the loess window for time-varying coefficients, which should be odd. The default (NULL), or `Inf`, gives constant coefficients. A time-varying coefficient should usually vary more slowly than the trend, so its window should be longer than the trend window. \cr
#'   `degree` \tab The degree of the coefficients' locally-fitted polynomial in time, zero or one (the default). \cr
#'   `jump`   \tab Integers at least one to increase speed of the smoother. Linear interpolation of the coefficients happens between every `jump`th value.
#' }
#' }
#'
#' @references
#' R. B. Cleveland, W. S. Cleveland, J.E. McRae, and I. Terpenning (1990) STL: A Seasonal-Trend Decomposition Procedure Based on Loess. Journal of Official Statistics, 6, 3–73.
#'
#' K. Bandara, R. J. Hyndman and C. Bergmeir (2025) MSTL: A seasonal-trend decomposition algorithm for time series with multiple seasonal patterns. International Journal of Operational Research, 52(1), 79–98.
#'
#' P. Speckman (1988) Kernel smoothing in partial linear models. Journal of the Royal Statistical Society, Series B, 50(3), 413–436.
#'
#' W. S. Cleveland, E. Grosse and W. M. Shyu (1991) Local regression models. Chapter 8 of Statistical Models in S, eds J. M. Chambers and T. J. Hastie, Wadsworth & Brooks/Cole.
#'
#' Bergmeir, C., R. J. Hyndman, and J. M. Benitez (2016). Bagging Exponential Smoothing Methods using STL Decomposition and Box-Cox Transformation. International Journal of Forecasting 32, 303-312.
#'
#' @examples
#' as_tsibble(USAccDeaths) %>%
#'   model(STL(value ~ trend(window = 10))) %>%
#'   components()
#'
#' # Multiple seasonality, with an effect of temperature that varies over time
#' # (with a window of two weeks)
#' elec <- tsibbledata::vic_elec[1:(48*7*8),]
#' elec %>%
#'   model(STL(Demand ~ season(period = "day") + season(period = "week") +
#'               xreg(Temperature, window = 48*7*2 + 1))) %>%
#'   components()
#'
#' # Window sizes used, including those chosen automatically
#' as_tsibble(USAccDeaths) %>%
#'   model(STL(value)) %>%
#'   fabletools::glance()
#'
#' # Coefficients of the regressors
#' us_deaths <- as_tsibble(USAccDeaths)
#' us_deaths$step <- seq_len(nrow(us_deaths)) >= 30
#' us_deaths %>%
#'   model(STL(value ~ season(window = "periodic") + step)) %>%
#'   fabletools::tidy()
#'
#' # Block bootstrapped series
#' as_tsibble(USAccDeaths) %>%
#'   model(STL(log(value))) %>%
#'   generate(as_tsibble(USAccDeaths), times = 3)
#'
#' @order 1
#' @importFrom stats ts stl
#' @importFrom fabletools new_model_class new_model_definition
#' @export
STL <- function(formula, iterations = NULL, ...){
  dcmp <- new_model_class("STL",
                          train = train_stl, specials = specials_stl,
                          check = all_tsbl_checks)
  new_model_definition(dcmp, !!enquo(formula), iterations = iterations, ...)
}

