stl_nextodd <- function(x){
  x <- round(x)
  as.integer(if (x %% 2 == 0) x + 1 else x)
}
stl_win_check <- function(k) max(3L, stl_nextodd(k))
stl_deg_check <- function(deg, what){
  deg <- as.integer(deg)
  if (length(deg) != 1L || is.na(deg) || deg < 0L || deg > 1L) {
    abort(sprintf("The %s degree must be 0 or 1.", what))
  }
  deg
}
stl_jump <- function(jump, window){
  max(1L, as.integer(jump %||% ceiling(window/10)))
}
# Seasonal periods which are an integer up to rounding error are made exact, as
# in stats::ts(), since non-integer periods are otherwise truncated.
stl_round_period <- function(period){
  near <- which(abs(period - round(period)) < getOption("ts.eps"))
  period[near] <- round(period[near])
  period
}
stl_is_periodic <- function(window){
  if (is.character(window)) {
    if (is.na(pmatch(window, "periodic"))) {
      abort("Unknown string value for the seasonal window, use \"periodic\".")
    }
    return(TRUE)
  }
  is.numeric(window) && isTRUE(is.infinite(window) && window > 0)
}

#' Seasonal-trend decomposition by loess with any number of seasonalities
#'
#' The engine underlying [STL()]. Defaults for windows, degrees and jumps
#' follow [stats::stl()], and with one seasonal component the decomposition is
#' identical to [stats::stl()] (except for periodic seasonality, which is
#' estimated within the inner loop rather than by averaging afterwards).
#'
#' @param y A numeric vector of finite values.
#' @param seasons A list of seasonal components, each a list with elements
#'   `period`, and optionally `window` (required unless periodic), `degree`
#'   and `jump`. A `window` of `"periodic"` or `Inf` gives a fixed seasonal
#'   pattern.
#' @param trend,lowpass Lists with optional elements `window`, `degree` and
#'   `jump`. The low-pass arguments are applied to every seasonal component.
#' @param xreg Regressors (without an intercept), whose effects are estimated
#'   jointly with the components: a numeric matrix of regressors with
#'   constant coefficients, or a list of terms, each a list with element `x`
#'   (a numeric vector or matrix) and optionally `window`, `degree` and
#'   `jump`. A finite `window` gives the regressors time-varying coefficients,
#'   estimated by loess of the series' remainder on the regressors' remainders
#'   (with `degree` defaulting to 1).
#' @param robust,outer As in [stats::stl()].
#' @param inner The number of inner loop iterations, or with `tol`, the
#'   maximum number. Defaults to 2, or 1 if `robust` (as in [stats::stl()]),
#'   except with multiple seasonal components (without `robust`), which
#'   default to at most 3 iterations (see `stl_default_inner`). With `tol` and
#'   no `inner`, at most 100 iterations.
#' @param tol If not `NULL`, the inner loop stops once no component changes
#'   by more than `tol` relative to its range.
#'
#' @return A list with the `trend`, a list of `seasonal` components (ordered
#'   by period), a matrix of the `xreg` effects and their `coefficients` (a
#'   vector, `NA` for time-varying coefficients), a matrix of the coefficients
#'   at each time (`xreg_coefficients`), the
#'   `remainder`, robustness `weights`, the number of inner `iterations` in
#'   each outer iteration, and the `windows`, `degrees` and `jumps` used.
#'
#' @noRd
stl_engine <- function(y, seasons = list(), trend = list(), lowpass = list(),
                       xreg = NULL, robust = FALSE, inner = NULL,
                       outer = NULL, tol = NULL){
  y <- as.double(y)
  n <- length(y)
  if (anyNA(y)) {
    abort("STL decomposition does not support series with missing values.")
  }
  if (!all(is.finite(y))) {
    abort("STL decomposition does not support series with infinite values.")
  }
  xreg <- stl_xreg_terms(xreg, n)
  X <- xreg$x

  # Backfitting multiple seasonal components takes one more inner iteration
  # than STL's two (see stl_default_inner). With robustness iterations the
  # default is one inner iteration per outer iteration, as in stats::stl().
  if (is.null(inner) && length(seasons) > 1 && !robust) {
    if (is.null(tol)) {
      inner <- stl_default_inner
      tol <- stl_default_tol
    } else {
      # Iterate to the requested tolerance
      inner <- 100L
    }
  }
  inner <- inner %||% if (robust) 1L else 2L
  outer <- outer %||% if (robust) 15L else 0L
  if (length(inner) != 1L || is.na(inner) || inner < 1) {
    abort("The number of inner iterations must be at least 1.")
  }

  t.degree <- stl_deg_check(trend$degree %||% 1L, "trend")
  l.degree <- stl_deg_check(lowpass$degree %||% t.degree, "low-pass")

  # Resolve each seasonal component's windows, degrees and jumps, as in
  # stats::stl(), into one vector per argument.
  spec <- vapply(seasons, function(s){
    period <- s$period
    if (!is.numeric(period) || length(period) != 1L || period < 2) {
      abort("Seasonal periods must be a single number of at least 2.")
    }
    period <- stl_round_period(period)
    if (n <= 2 * period) {
      abort("The series must contain more than two seasonal periods.")
    }
    periodic <- stl_is_periodic(s$window)
    window <- s$window
    degree <- s$degree %||% 0L
    if (periodic) {
      window <- 10 * n + 1
      degree <- 0L
    }
    if (is.null(window)) abort("A seasonal window must be specified.")
    s.window <- stl_win_check(window)
    l.window <- stl_win_check(lowpass$window %||% stl_nextodd(period))
    c(period = period, periodic = periodic,
      # stats::stl() computes the default trend window from the unchecked
      # seasonal window
      raw_window = window, window = s.window,
      degree = stl_deg_check(degree, "seasonal"),
      jump = stl_jump(s$jump, s.window),
      l.window = l.window, l.jump = stl_jump(lowpass$jump, l.window))
  }, c(period = 0, periodic = 0, raw_window = 0, window = 0, degree = 0,
       jump = 0, l.window = 0, l.jump = 0))
  # Seasonal components are estimated in order of increasing period, and each
  # is separated from those of shorter periods.
  season_names <- names(seasons)
  if (is.unsorted(spec["period", ])) {
    ord <- order(spec["period", ])
    spec <- spec[, ord, drop = FALSE]
    season_names <- season_names[ord]
  }
  spec <- lapply(set_names(rownames(spec)), function(r) spec[r, ])
  if (anyDuplicated(as.integer(spec$period))) {
    abort("Each seasonal component must have a different period.")
  }
  nseas <- length(spec$period)

  # Default trend window from the longest seasonal period, as in stats::stl()
  t.window <- trend$window
  if (is.null(t.window)) {
    t.window <- if (nseas > 0) {
      ceiling(1.5 * spec$period[nseas] / (1 - 1.5 / spec$raw_window[nseas]))
    } else {
      stl_trend_window_nonseasonal(n)
    }
  }
  t.window <- stl_win_check(t.window)
  t.jump <- stl_jump(trend$jump, t.window)

  fit <- stl_cpp(
    y, X,
    x_window = xreg$window, x_degree = xreg$degree, x_jump = xreg$jump,
    period = as.integer(spec$period),
    s_window = as.integer(spec$window),
    s_degree = as.integer(spec$degree),
    s_jump = as.integer(spec$jump),
    s_periodic = as.logical(spec$periodic),
    t_window = t.window, t_degree = t.degree, t_jump = t.jump,
    l_window = as.integer(spec$l.window),
    l_degree = rep(l.degree, nseas),
    l_jump = as.integer(spec$l.jump),
    inner = as.integer(inner), outer = as.integer(outer),
    tol = if (is.null(tol)) 0 else as.double(tol)
  )

  names(fit$seasonal) <- season_names
  remainder <- y - fit$trend
  for (s in fit$seasonal) remainder <- remainder - s
  coef_t <- fit$coefficients
  colnames(coef_t) <- colnames(X)
  varying <- xreg$window > 0
  coef <- set_names(as.double(ifelse(varying, NA_real_, coef_t[1L, ])), colnames(X))
  # The effect of each regressor (aliased regressors have no effect)
  coef_t[is.na(coef_t)] <- 0
  effects <- X * coef_t
  if (NCOL(X) > 0) remainder <- remainder - rowSums(effects)
  list(
    trend = fit$trend,
    seasonal = fit$seasonal,
    xreg = effects,
    coefficients = coef,
    xreg_coefficients = coef_t,
    remainder = remainder,
    weights = fit$weights,
    iterations = fit$iterations,
    windows = list(
      trend = t.window,
      seasonal = as.double(ifelse(as.logical(spec$periodic), Inf, spec$window)),
      lowpass = as.integer(spec$l.window),
      xreg = set_names(ifelse(varying, xreg$window, Inf), colnames(X))
    ),
    degrees = list(trend = t.degree, seasonal = as.integer(spec$degree), lowpass = l.degree,
                   xreg = set_names(xreg$degree, colnames(X))),
    jumps = list(trend = t.jump, seasonal = as.integer(spec$jump), lowpass = as.integer(spec$l.jump),
                 xreg = set_names(xreg$jump, colnames(X)))
  )
}

# Resolve regressors into one matrix, with the window (0 for a constant
# coefficient), degree and jump of each column.
stl_xreg_terms <- function(xreg, n){
  if (is.null(xreg)) xreg <- list()
  if (!is.list(xreg) || is.data.frame(xreg)) xreg <- list(list(x = xreg))
  terms <- lapply(seq_along(xreg), function(k){
    term <- xreg[[k]]
    x <- term$x
    if (is.null(dim(x))) {
      x <- matrix(x, ncol = 1L, dimnames = list(NULL, names(xreg)[k]))
    }
    x <- as.matrix(x)
    storage.mode(x) <- "double"
    rownames(x) <- NULL
    if (NROW(x) != n) {
      abort("The regressors must have one row for each observation.")
    }
    if (anyNA(x)) {
      abort("STL decomposition does not support regressors with missing values.")
    }
    if (!all(is.finite(x))) {
      abort("STL decomposition does not support regressors with infinite values.")
    }
    window <- term$window
    if (is.null(window) || isTRUE(is.infinite(window) && window > 0)) {
      # A constant coefficient
      window <- 0L
      degree <- jump <- NA_integer_
    } else {
      if (!is.numeric(window) || length(window) != 1L || is.na(window) || window < 1) {
        abort("Regressor windows must be a single positive number, or `Inf` for a constant coefficient.")
      }
      window <- stl_win_check(window)
      degree <- stl_deg_check(term$degree %||% 1L, "regressor")
      jump <- stl_jump(term$jump, window)
    }
    p <- NCOL(x)
    list(x = x, window = rep(as.integer(window), p),
         degree = rep(as.integer(degree), p), jump = rep(as.integer(jump), p))
  })
  x <- do.call(cbind, c(list(matrix(double(), n, 0L)), lapply(terms, `[[`, "x")))
  if (NCOL(x) > 0) {
    nms <- colnames(x) %||% rep("", NCOL(x))
    nms[is.na(nms) | nms == ""] <- paste0("xreg", seq_len(NCOL(x)))[is.na(nms) | nms == ""]
    colnames(x) <- nms
  }
  get <- function(what) as.integer(unlist(lapply(terms, `[[`, what)))
  list(x = x, window = get("window"), degree = get("degree"), jump = get("jump"))
}

# Default number of inner iterations for multiple seasonal components. Fully
# converged backfitting is not the most accurate decomposition: components with
# long periods (a yearly period observed for three years) are nearly collinear
# with the trend and with each other, so they are weakly identified and the
# iterations keep moving along directions the data cannot determine, giving
# worse estimates as well as being slow. Stopping early regularises these, as
# it does for any backfitting. In simulations of daily and hourly series with
# two or three seasonal periods (deterministic and stochastic seasonality, as
# in Bandara et al., 2025), RMSE against the true components was lowest at 3
# iterations, which matches fully converged backfitting where the components
# are well identified (and so is better than MSTL's sweeps, which are not
# estimated jointly with the trend), and is much better where they are not.
# With robustness iterations, one inner iteration per outer iteration was best.
stl_default_inner <- 3L

# Default convergence tolerance for stopping early: the largest change in any
# component relative to its range.
stl_default_tol <- 1e-3

# Default trend window without seasonality. STL's rule for the trend window,
# nextodd(ceiling(1.5 * period / (1 - 1.5 / s.window))), gives a window of 3
# for period 1, which reproduces the series (the tricube weights give zero
# weight to the window's end points). Instead use a tenth of the series (and
# at least 5), which smooths about as much as stats::supsmu() did for STL()
# before non-seasonal series were decomposed with STL.
stl_trend_window_nonseasonal <- function(n){
  max(5, ceiling(n / 10))
}
