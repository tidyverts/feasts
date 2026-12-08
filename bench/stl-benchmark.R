# Benchmarks for the compiled STL engine (R/stl-engine.R, src/stl.cpp).
#
# Not run as part of the tests. From the package root:
#   Rscript bench/stl-benchmark.R
#
# Compares:
#   * single seasonality: stl_engine() against stats::stl()
#   * multiple seasonality: stl_engine() against the previous STL() estimation
#     (repeated stats::stl() calls, see bench/legacy-stl.R)
#   * no seasonality: stl_engine() against stats::supsmu(), previously used
#     for non-seasonal STL()
#   * regressors: the cost of estimating regression terms (constant or
#     time-varying), which decomposes each regressor alongside the series

# devtools::load_all() compiles without optimisation (-O0), so benchmark an
# installed copy of the package instead.
lib <- tempfile("feasts-bench-lib")
dir.create(lib)
system2(file.path(R.home("bin"), "R"),
        c("CMD", "INSTALL", "--preclean", "--no-docs", "--no-help", paste0("--library=", lib), "."),
        stdout = FALSE)
ns <- loadNamespace("feasts", lib.loc = lib)
bench_env <- new.env(parent = ns)
sys.source("bench/legacy-stl.R", envir = bench_env)
stl_engine <- get("stl_engine", ns)
legacy_estimate_stl <- get("legacy_estimate_stl", bench_env)
library(bench)

set.seed(2026)
make_series <- function(n, periods){
  t <- seq_len(n)
  Reduce(`+`, lapply(periods, function(p) sin(2 * pi * t / p)), cumsum(rnorm(n)) / 10)
}

summarise_bench <- function(case, n, robust, res){
  data.frame(case = case, n = n, robust = robust,
             expression = as.character(res$expression),
             median_ms = round(as.numeric(res$median) * 1000, 3),
             mem_alloc_kb = round(as.numeric(res$mem_alloc) / 1024, 1))
}

# Single seasonality ----------------------------------------------------------
cases <- expand.grid(n = c(120, 1200, 12000), robust = c(FALSE, TRUE))
single <- do.call(rbind, Map(function(n, robust){
  x <- ts(make_series(n, 12), frequency = 12)
  res <- bench::mark(
    stats = stats::stl(x, s.window = 11, robust = robust),
    feasts = stl_engine(as.numeric(x), list(list(period = 12, window = 11)), robust = robust),
    check = FALSE, min_iterations = 20
  )
  summarise_bench("single", n, robust, res)
}, cases$n, cases$robust))

# Multiple seasonality --------------------------------------------------------
multi <- do.call(rbind, lapply(c(48 * 7 * 4, 48 * 7 * 20), function(n){
  y <- make_series(n, c(48, 336))
  res <- bench::mark(
    legacy = legacy_estimate_stl(y, list(), list(d = list(period = 48), w = list(period = 336)), list()),
    feasts = stl_engine(y, list(d = list(period = 48, window = 11), w = list(period = 336, window = 15))),
    feasts_inner2 = stl_engine(y, list(d = list(period = 48, window = 11), w = list(period = 336, window = 15)),
                               inner = 2),
    check = FALSE, min_iterations = 10
  )
  summarise_bench("multiple", n, FALSE, res)
}))

# No seasonality --------------------------------------------------------------
none <- do.call(rbind, lapply(c(100, 1000, 10000), function(n){
  y <- make_series(n, numeric())
  res <- bench::mark(
    supsmu = stats::supsmu(seq_along(y), y),
    feasts = stl_engine(y),
    check = FALSE, min_iterations = 20
  )
  summarise_bench("none", n, FALSE, res)
}))

# Regressors ------------------------------------------------------------------
xreg <- do.call(rbind, lapply(c(1200, 12000), function(n){
  y <- make_series(n, 12)
  X <- matrix(rnorm(n * 3), n, 3)
  res <- bench::mark(
    feasts = stl_engine(y, list(list(period = 12, window = 11))),
    feasts_xreg3 = stl_engine(y, list(list(period = 12, window = 11)), xreg = X),
    feasts_xreg3_varying = stl_engine(y, list(list(period = 12, window = 11)),
                                      xreg = list(list(x = X, window = 101))),
    check = FALSE, min_iterations = 20
  )
  summarise_bench("xreg", n, FALSE, res)
}))

results <- rbind(single, multi, none, xreg)
print(results, row.names = FALSE)
