# A slow, plain R reference implementation of STL with any number of seasonal
# components, written directly from the description of the algorithm in
# Cleveland et al. (1990) and the conventions of stats::stl(). It is used as an
# independent check of the compiled implementation.

ref_stlest <- function(y, len, ideg, xs, nleft, nright, rw = NULL){
  n <- length(y)
  h <- max(xs - nleft, nright - xs)
  if (len > n) h <- h + (len - n) %/% 2
  j <- nleft:nright
  r <- abs(j - xs)
  w <- ifelse(r <= 0.999 * h, ifelse(r <= 0.001 * h, 1, (1 - (r/h)^3)^3), 0)
  if (!is.null(rw)) w <- w * rw[j]
  if (sum(w) <= 0) return(NA_real_)
  w <- w / sum(w)
  if (h > 0 && ideg > 0) {
    a <- sum(w * j)
    c <- sum(w * (j - a)^2)
    if (sqrt(c) > 0.001 * (n - 1)) w <- w * ((xs - a) / c * (j - a) + 1)
  }
  sum(w * y[j])
}

ref_stless <- function(y, len, ideg, njump, rw = NULL){
  n <- length(y)
  if (n < 2) return(y)
  jump <- min(njump, n - 1)
  at <- unique(c(seq(1, n, by = jump), n))
  nsh <- (len + 1) %/% 2
  fit <- vapply(at, function(i){
    if (len >= n) {
      nleft <- 1; nright <- n
    } else {
      nleft <- min(max(1, i - nsh + 1), n - len + 1); nright <- nleft + len - 1
    }
    out <- ref_stlest(y, len, ideg, i, nleft, nright, rw)
    if (is.na(out)) y[i] else out
  }, numeric(1))
  stats::approx(at, fit, xout = seq_len(n))$y
}

ref_ma <- function(x, len) as.numeric(stats::filter(x, rep(1/len, len), sides = 1))[-seq_len(len - 1)]

ref_cycle_subseries <- function(y, np, ns, isdeg, nsjump, periodic, rw = NULL){
  n <- length(y)
  out <- numeric(n + 2 * np)
  for (j in seq_len(np)) {
    idx <- seq(j, n, by = np)
    k <- length(idx)
    sub <- y[idx]
    sub_rw <- if (!is.null(rw)) rw[idx]
    if (periodic) {
      w <- sub_rw %||% rep(1, k)
      sm <- rep(if (sum(w) > 0) sum(w * sub) / sum(w) else mean(sub), k + 2)
    } else {
      mid <- ref_stless(sub, ns, isdeg, nsjump, sub_rw)
      first <- ref_stlest(sub, ns, isdeg, 0, 1, min(ns, k), sub_rw)
      last <- ref_stlest(sub, ns, isdeg, k + 1, max(1, k - ns + 1), k, sub_rw)
      sm <- c(if (is.na(first)) mid[1] else first, mid,
              if (is.na(last)) mid[k] else last)
    }
    out[seq(j, by = np, length.out = k + 2)] <- sm
  }
  out
}

ref_rwt <- function(y, fit){
  r <- abs(y - fit)
  n <- length(r)
  s <- sort(r)
  cmad <- 3 * (s[n %/% 2 + 1] + s[n - n %/% 2])
  ifelse(r <= 0.001 * cmad, 1, ifelse(r <= 0.999 * cmad, (1 - (r / cmad)^2)^2, 0))
}

# Remove the fixed pattern of period np: centred (weighted) cycle-subseries means
ref_remove_fixed <- function(x, np, rw = NULL){
  phase <- (seq_along(x) - 1) %% np
  w <- rw %||% rep(1, length(x))
  m <- vapply(split(seq_along(x), phase), function(i){
    if (sum(w[i]) > 0) sum(w[i] * x[i]) / sum(w[i]) else mean(x[i])
  }, numeric(1))
  x - unname(m - mean(m))[phase + 1]
}

ref_gcd <- function(a, b) if (b == 0) a else ref_gcd(b, a %% b)

# One inner loop iteration for series y, updating the components in `state`
ref_inner_step <- function(y, state, seasons, nt, itdeg, ntjump, rw){
  n <- length(y)
  for (k in seq_along(seasons)) {
    s <- seasons[[k]]
    detrended <- y - state$trend - Reduce(`+`, state$seas[-k], numeric(n))
    C <- ref_cycle_subseries(detrended, s$np, s$ns, s$isdeg, s$nsjump, s$periodic, rw)
    L <- ref_stless(ref_ma(ref_ma(ref_ma(C, s$np), s$np), 3), s$nl, s$ildeg, s$nljump)
    sk <- C[s$np + seq_len(n)] - L
    for (j in seq_len(k - 1)) {
      g <- ref_gcd(seasons[[j]]$np, s$np)
      if (g > 1) sk <- ref_remove_fixed(sk, g, rw)
    }
    state$seas[[k]] <- sk
  }
  state$trend <- ref_stless(y - Reduce(`+`, state$seas, numeric(n)), nt, itdeg, ntjump, rw)
  state
}

ref_rel_change <- function(prev, cur){
  d <- max(abs(cur - prev))
  if (d == 0) 0 else d / diff(range(cur))
}

# Varying coefficient of x in r by loess: at each fitted point, penalised
# weighted least squares of r on x and x * (t - i) / h with the tricube (and
# robustness) weights of ref_stlest(), shrinking the local intercept towards
# the constant coefficient (and the slope towards zero).
ref_vcless <- function(r, x, len, ideg, njump, rw = NULL){
  n <- length(r)
  W <- rw %||% rep(1, n)
  if (!(sum(W * x^2) > 0)) return(rep(NA_real_, n))
  beta0 <- sum(W * x * r) / sum(W * x^2)
  lambda_per_weight <- 0.01 * sum(W * x^2) / sum(W)
  jump <- min(njump, n - 1)
  at <- unique(c(seq(1, n, by = jump), n))
  nsh <- (len + 1) %/% 2
  fit <- vapply(at, function(i){
    if (len >= n) {
      nleft <- 1; nright <- n
    } else {
      nleft <- min(max(1, i - nsh + 1), n - len + 1); nright <- nleft + len - 1
    }
    h <- max(i - nleft, nright - i)
    if (len > n) h <- h + (len - n) %/% 2
    j <- nleft:nright
    d <- abs(j - i)
    w <- ifelse(d <= 0.999 * h, ifelse(d <= 0.001 * h, 1, (1 - (d/h)^3)^3), 0)
    if (!is.null(rw)) w <- w * rw[j]
    X <- cbind(x[j], if (ideg > 0) x[j] * (j - i) / h)
    lambda <- lambda_per_weight * sum(w)
    A <- crossprod(X, w * X) + diag(lambda, ncol(X))
    b <- crossprod(X, w * r[j]) + c(lambda * beta0, if (ideg > 0) 0)
    solve(A, b)[1]
  }, numeric(1))
  stats::approx(at, fit, xout = seq_len(n))$y
}

# Regression of e on the remainders E: constant coefficients (window 0) by
# weighted least squares, time-varying ones by ref_vcless(), backfitted.
ref_regress <- function(e, E, xwin, xdeg, xjump, rw){
  n <- length(e)
  w <- rw %||% rep(1, n)
  fixed <- which(xwin == 0)
  varying <- which(xwin > 0)
  coef <- matrix(NA_real_, n, ncol(E))
  part <- matrix(0, n, length(varying))
  beta <- rep(NA_real_, length(fixed))
  fixed_fit <- numeric(n)
  for (iter in seq_len(if (length(varying)) 100 else 1)) {
    old <- cbind(fixed_fit, part)
    if (length(fixed)) {
      beta <- unname(stats::lm.wfit(E[, fixed, drop = FALSE], e - rowSums(part), w)$coefficients)
      fixed_fit <- drop(E[, fixed, drop = FALSE] %*% ifelse(is.na(beta), 0, beta))
    }
    for (v in seq_along(varying)) {
      j <- varying[v]
      r <- e - fixed_fit - rowSums(part[, -v, drop = FALSE])
      coef[, j] <- ref_vcless(r, E[, j], xwin[j], xdeg[j], xjump[j], rw)
      part[, v] <- ifelse(is.na(coef[, j]), 0, coef[, j]) * E[, j]
    }
    if (length(varying) && iter > 1 &&
        max(vapply(seq_len(ncol(old)), function(k) ref_rel_change(old[, k], cbind(fixed_fit, part)[, k]), 1)) <= 1e-6) break
  }
  coef[, fixed] <- rep(beta, each = n)
  coef
}

# seasons: list of lists with np, ns, isdeg, nsjump, periodic, nl, ildeg,
# nljump, in order of increasing period. xreg: matrix of regressors, with the
# window (0 for a constant coefficient), degree and jump of each.
ref_stl <- function(y, seasons, nt, itdeg, ntjump, inner, outer, tol = 0,
                    xreg = matrix(0, length(y), 0), xwin = integer(ncol(xreg)),
                    xdeg = integer(ncol(xreg)), xjump = integer(ncol(xreg))){
  n <- length(y)
  new_state <- function(.) list(trend = numeric(n), seas = lapply(seasons, function(s) numeric(n)))
  fitted <- function(st) st$trend + Reduce(`+`, st$seas, numeric(n))
  inner_loop <- function(series, state, rw){
    for (it in seq_len(inner)) {
      prev <- state
      state <- Map(ref_inner_step, series, state,
                   MoreArgs = list(seasons = seasons, nt = nt, itdeg = itdeg,
                                   ntjump = ntjump, rw = rw))
      if (tol > 0) {
        change <- max(unlist(Map(function(p, s){
          c(ref_rel_change(p$trend, s$trend), unlist(Map(ref_rel_change, p$seas, s$seas)))
        }, prev, state)))
        if (change <= tol) break
      }
    }
    state
  }
  series <- c(list(y), lapply(seq_len(ncol(xreg)), function(j) xreg[, j]))
  state <- lapply(series, new_state)
  adj_state <- list(new_state())
  varying <- any(xwin > 0)
  rw <- NULL
  coef <- matrix(NA_real_, n, ncol(xreg))
  for (o in 0:outer) {
    state <- inner_loop(series, state, rw)
    fit <- fitted(state[[1]])
    if (ncol(xreg) > 0) {
      E <- xreg - vapply(state[-1], fitted, numeric(n))
      coef <- ref_regress(y - fit, E, xwin, xdeg, xjump, rw)
      b <- ifelse(is.na(coef), 0, coef)
      if (!varying) {
        fit <- fit + rowSums(E * b)
      } else {
        effects <- rowSums(xreg * b)
        adj_state <- inner_loop(list(y - effects), adj_state, rw)
        fit <- fitted(adj_state[[1]]) + effects
      }
    }
    if (o < outer) rw <- ref_rwt(y, fit)
  }
  b <- ifelse(is.na(coef), 0, coef)
  if (varying) {
    out <- adj_state[[1]]
  } else {
    out <- state[[1]]
    for (j in seq_len(ncol(xreg))) {
      out$trend <- out$trend - b[1, j] * state[[1 + j]]$trend
      out$seas <- Map(function(s, sx) s - b[1, j] * sx, out$seas, state[[1 + j]]$seas)
    }
  }
  list(trend = out$trend, seasonal = out$seas, coefficients = coef,
       weights = rw %||% rep(1, n))
}

# Spec for ref_stl() from the windows, degrees and jumps resolved by stl_engine()
ref_stl_from_engine <- function(y, fit, seasons, inner, outer, tol = 0,
                                xreg = matrix(0, length(y), 0)){
  xwin <- ifelse(is.infinite(fit$windows$xreg), 0L, fit$windows$xreg)
  seasons <- seasons[order(vapply(seasons, `[[`, numeric(1), "period"))]
  specs <- lapply(seq_along(seasons), function(k){
    list(np = as.integer(seasons[[k]]$period),
         ns = fit$windows$seasonal[[k]], isdeg = fit$degrees$seasonal[[k]],
         nsjump = fit$jumps$seasonal[[k]],
         periodic = is.infinite(fit$windows$seasonal[[k]]),
         nl = fit$windows$lowpass[[k]], ildeg = fit$degrees$lowpass,
         nljump = fit$jumps$lowpass[[k]])
  })
  ref_stl(y, specs, fit$windows$trend, fit$degrees$trend, fit$jumps$trend,
          inner, outer, tol = tol, xreg = xreg, xwin = xwin,
          xdeg = fit$degrees$xreg, xjump = fit$jumps$xreg)
}

# Robustness weights from an exact median, given the fit of the previous
# robustness iteration. stats::stl() occasionally selects the wrong median.
stats_stl_median_exact <- function(x, ..., outer){
  ok <- vapply(seq_len(outer), function(o){
    prev <- stats::stl(x, ..., outer = o - 1)
    fit <- rowSums(prev$time.series[, c("seasonal", "trend")])
    isTRUE(all.equal(stats::stl(x, ..., outer = o)$weights,
                     ref_rwt(as.numeric(x), fit), tolerance = 1e-12))
  }, logical(1))
  all(ok)
}

# Run stl_engine() with stats::stl() argument conventions for one seasonality
engine_as_stats <- function(x, s.window, s.degree = 0, t.window = NULL,
                            t.degree = 1, l.window = NULL, l.degree = t.degree,
                            s.jump = NULL, t.jump = NULL, l.jump = NULL,
                            robust = FALSE, inner = if (robust) 1 else 2,
                            outer = if (robust) 15 else 0){
  stl_engine(
    as.numeric(x),
    seasons = list(list(period = stats::frequency(x), window = s.window,
                        degree = s.degree, jump = s.jump)),
    trend = list(window = t.window, degree = t.degree, jump = t.jump),
    lowpass = list(window = l.window, degree = l.degree, jump = l.jump),
    robust = robust, inner = inner, outer = outer
  )
}
