# Accuracy of STL() with multiple seasonal components against MSTL's sweeps,
# on simulated series with known components.
#
# Not run as part of the tests. From the package root:
#   Rscript bench/stl-multiple-seasonality.R [replicates] [cores]
#
# The data generating processes follow Bandara, Hyndman and Bergmeir (2025),
# "MSTL: A seasonal-trend decomposition algorithm for time series with multiple
# seasonal patterns": a trend (quadratic with random coefficients, or the
# integral of a random walk), seasonal components of five random Fourier
# pairs (whose coefficients change from cycle to cycle with variance
# `sigma2` when stochastic), and white noise with standard deviation `gamma`,
# for daily data (periods 7 and 365, three years) and hourly data (periods
# 24 and 168, three weeks), and also hourly data with yearly seasonality
# (periods 24, 168 and 8760). Windows are periodic for deterministic
# seasonality, and otherwise 11, 15, 19.
#
# Compared:
#   * `mstl`: each period in turn estimated by a single seasonal STL (identical
#     to stats::stl()), for two sweeps, as in MSTL (see bench/legacy-stl.R)
#   * `joint_<k>`: the joint backfitting of STL() with k inner iterations
#   * `joint_converged`: the same iterated until the components converge
# and, with outliers added to the noise, the robust versions of each.
#
# The root mean square error of each estimated component from the true
# component is averaged over the replicates. `total` is the root mean square
# of the errors of the trend and seasonal components.

args <- commandArgs(TRUE)
replicates <- as.integer(if (length(args) >= 1) args[1] else 40)
cores <- as.integer(if (length(args) >= 2) args[2] else max(1, parallel::detectCores() - 2))

# devtools::load_all() compiles without optimisation (-O0), so use an installed
# copy of the package instead.
lib <- tempfile("feasts-bench-lib")
dir.create(lib)
system2(file.path(R.home("bin"), "R"),
        c("CMD", "INSTALL", "--preclean", "--no-docs", "--no-help", paste0("--library=", lib), "."),
        stdout = FALSE)
stl_engine <- get("stl_engine", loadNamespace("feasts", lib.loc = lib))

normalise <- function(x) { x <- x - mean(x); x / sd(x) }
fourier <- function(n, period, sigma2, pairs = 5) {
  t <- seq_len(n)
  cycle <- ceiling(t / period)
  out <- numeric(n)
  for (k in seq_len(pairs)) for (f in c(sin, cos)) {
    coef <- rnorm(1) + rnorm(max(cycle), sd = sqrt(sigma2))[cycle]
    out <- out + coef * f(2 * pi * k * t / period)
  }
  normalise(out)
}
rmse <- function(x, y) sqrt(mean((x - y)^2))

simulate <- function(periods, sigma2, gamma, outliers) {
  n <- 3 * max(periods) + 1
  t <- seq_len(n)
  trend <- if (sigma2 == 0) {
    N <- rnorm(2)
    N[1] * (t + n / (2 * (N[2] - 1)))^2
  } else {
    cumsum(cumsum(rnorm(n)))
  }
  season <- lapply(periods, fourier, n = n, sigma2 = sigma2)
  noise <- gamma * rnorm(n)
  if (outliers) {
    out <- runif(n) < 0.05
    noise[out] <- noise[out] + sample(c(-1, 1), sum(out), TRUE) * runif(sum(out), 3, 8)
  }
  list(y = normalise(trend) + Reduce(`+`, season) + noise,
       trend = normalise(trend), season = season, noise = noise)
}

# MSTL: sweeps over the periods, each estimated with its own STL
mstl <- function(y, seasons, sweeps = 2, robust = FALSE) {
  seas <- rep(list(0 * y), length(seasons))
  deseas <- y
  for (j in seq_len(sweeps)) for (i in seq_along(seasons)) {
    deseas <- deseas + seas[[i]]
    fit <- stl_engine(deseas, seasons = seasons[i], robust = robust)
    seas[[i]] <- fit$seasonal[[1]]
    deseas <- deseas - seas[[i]]
  }
  list(trend = fit$trend, seasonal = seas)
}
joint <- function(y, seasons, inner = NULL, tol = NULL, robust = FALSE) {
  fit <- stl_engine(y, seasons = seasons, inner = inner, tol = tol, robust = robust)
  list(trend = fit$trend, seasonal = fit$seasonal)
}

replicate_one <- function(seed, periods, sigma2, gamma, outliers) {
  set.seed(seed)
  d <- simulate(periods, sigma2, gamma, outliers)
  windows <- if (sigma2 == 0) as.list(rep("periodic", length(periods))) else as.list(7 + 4 * seq_along(periods))
  seasons <- Map(function(p, w) list(period = p, window = w), periods, windows)
  methods <- list(
    mstl = function() mstl(d$y, seasons, robust = outliers),
    joint_1 = function() joint(d$y, seasons, 1L, robust = outliers),
    joint_2 = function() joint(d$y, seasons, 2L, robust = outliers),
    joint_3 = function() joint(d$y, seasons, 3L, robust = outliers),
    joint_5 = function() joint(d$y, seasons, 5L, robust = outliers),
    joint_converged = function() joint(d$y, seasons, 100L, tol = 1e-3, robust = outliers)
  )
  do.call(rbind, lapply(names(methods), function(m) {
    time <- system.time(est <- methods[[m]]())[["elapsed"]]
    err <- c(trend = rmse(est$trend, d$trend),
             vapply(seq_along(periods), function(i) rmse(est$seasonal[[i]], d$season[[i]]), 0))
    data.frame(method = m, seed = seed, total = sqrt(mean(err^2)), time = time,
               t(setNames(err, c("trend", paste0("season_", periods)))))
  }))
}

scenarios <- rbind(
  expand.grid(data = "daily", outliers = c(FALSE, TRUE), sigma2 = c(0, 0.05), stringsAsFactors = FALSE),
  expand.grid(data = "hourly", outliers = c(FALSE, TRUE), sigma2 = c(0, 0.05), stringsAsFactors = FALSE),
  expand.grid(data = "hourly + yearly", outliers = FALSE, sigma2 = c(0, 0.05), stringsAsFactors = FALSE)
)
periods <- list(daily = c(7, 365), hourly = c(24, 168), `hourly + yearly` = c(24, 168, 8760))

for (i in seq_len(nrow(scenarios))) {
  sc <- scenarios[i, ]
  res <- parallel::mclapply(seq_len(replicates), function(seed) {
    replicate_one(seed, periods[[sc$data]], sc$sigma2, gamma = 0.4, outliers = sc$outliers)
  }, mc.cores = cores)
  res <- do.call(rbind, res)
  cols <- setdiff(names(res), c("method", "seed"))
  out <- aggregate(res[cols], list(method = res$method), mean)
  cat(sprintf("\n%s data, %s seasonality%s (%d replicates)\n", sc$data,
              if (sc$sigma2 == 0) "deterministic" else "stochastic",
              if (sc$outliers) ", with outliers (robust)" else "", replicates))
  print(out[order(out$total), ], digits = 3, row.names = FALSE)
}
