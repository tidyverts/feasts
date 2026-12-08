// Seasonal-trend decomposition by loess (STL), generalised to any number
// (including zero) of seasonal components.
//
// The loess smoother, cycle-subseries smoother, low-pass filter and
// robustness weights are a port of R's src/library/stats/src/stl.c
// (Copyright (C) 1999-2026 The R Core Team, GPL (>= 2)), itself a translation
// of the netlib Fortran by R.B. Cleveland, W.S. Cleveland, J.E. McRae and
// I. Terpenning. With exactly one seasonal component the decomposition is
// identical to stats::stl().
//
// Differences from stats::stl():
//   * Seasonal components are estimated in turn within each inner iteration,
//     each from the series with the trend and all other seasonal components
//     removed (a backfitting extension of step 1 of the inner loop).
//     Each seasonal component also has removed from it any fixed pattern it
//     shares with a shorter period, in the same way that the low-pass filter
//     removes the trend from it, so that the decomposition is unique.
//   * The inner loop may iterate until the components converge (backfitting).
//   * Linear regression terms are estimated jointly with the components by
//     double residual regression.
//   * With no seasonal components the inner loop reduces to loess smoothing of
//     the trend, still with optional robustness iterations.
//   * Periodic seasonality is estimated within the loop as the (robustness
//     weighted) mean of each cycle-subseries, rather than by averaging the
//     seasonal component after the decomposition is complete.

#include <cpp11.hpp>

#include <algorithm>
#include <cmath>
#include <vector>

namespace {

struct season_spec {
  int np;         // period
  int ns;         // seasonal window
  int isdeg;      // seasonal degree
  int nsjump;     // seasonal jump
  bool periodic;  // fixed seasonal pattern
  int nl;         // low-pass window
  int ildeg;      // low-pass degree
  int nljump;     // low-pass jump
};

inline int odd_window(int x) {
  x = std::max(3, x);
  return (x % 2 == 0) ? x + 1 : x;
}

inline int gcd(int a, int b) { return b == 0 ? a : gcd(b, a % b); }

inline double cube(double x) { return x * x * x; }

// Local (degree 0 or 1) loess fit at xs, using y[nleft..nright] (1-indexed).
// w is workspace of at least length n.
bool stlest(const double* y, int n, int len, int ideg, double xs, double* ys,
            int nleft, int nright, double* w, bool use_rw, const double* rw) {
  double range = static_cast<double>(n - 1);
  double h = std::max(xs - static_cast<double>(nleft),
                      static_cast<double>(nright) - xs);
  if (len > n) {
    h += static_cast<double>((len - n) / 2);
  }
  double h9 = h * .999, h1 = h * .001, a = 0.;
  for (int j = nleft - 1; j < nright; ++j) {
    double r = std::fabs(static_cast<double>(j + 1) - xs);
    if (r <= h9) {
      w[j] = (r <= h1) ? 1. : cube(1. - cube(r / h));
      if (use_rw) w[j] *= rw[j];
      a += w[j];
    } else {
      w[j] = 0.;
    }
  }
  if (a <= 0.) return false;

  for (int j = nleft - 1; j < nright; ++j) w[j] /= a;
  if (h > 0. && ideg > 0) {
    a = 0.;
    for (int j = nleft - 1; j < nright; ++j) a += w[j] * static_cast<double>(j + 1);
    double b = xs - a, c = 0.;
    for (int j = nleft - 1; j < nright; ++j) {
      double d = static_cast<double>(j + 1) - a;
      c += w[j] * (d * d);
    }
    if (std::sqrt(c) > range * .001) {
      b /= c;
      for (int j = nleft - 1; j < nright; ++j) {
        w[j] *= b * (static_cast<double>(j + 1) - a) + 1.;
      }
    }
  }
  double out = 0.;
  for (int j = nleft - 1; j < nright; ++j) out += w[j] * y[j];
  *ys = out;
  return true;
}

// Local fitting along 1..n with STL's loess windows: fit(i, nleft, nright)
// sets ys[i] (0-indexed) from a fit using points nleft..nright (1-indexed),
// the len nearest neighbours of i + 1. Fits are made every njump points (and at
// the last point), with linear interpolation between.
template <class Fit>
void loess_scan(int n, int len, int njump, double* ys, Fit fit) {
  int newnj = std::min(njump, n - 1);
  int nleft = 1, nright = n;

  if (len >= n) {
    nleft = 1;
    nright = n;
    for (int i = 0; i < n; i += newnj) fit(i, nleft, nright);
  } else {
    int nsh = (len + 1) / 2;
    if (newnj == 1) {
      nleft = 1;
      nright = len;
      for (int i = 0; i < n; ++i) {
        if (i + 1 > nsh && nright != n) {
          ++nleft;
          ++nright;
        }
        fit(i, nleft, nright);
      }
    } else {
      for (int i = 0; i < n; i += newnj) {
        if (i + 1 < nsh) {
          nleft = 1;
          nright = len;
        } else if (i >= n - nsh) {
          nleft = n - len + 1;
          nright = n;
        } else {
          nleft = i + 1 - nsh + 1;
          nright = len + i + 1 - nsh;
        }
        fit(i, nleft, nright);
      }
    }
  }

  if (newnj != 1) {
    for (int i = 0; i < n - newnj; i += newnj) {
      double delta = (ys[i + newnj] - ys[i]) / static_cast<double>(newnj);
      for (int j = i + 1; j <= i + newnj - 1; ++j) {
        ys[j] = ys[i] + delta * static_cast<double>(j - i);
      }
    }
    int k = (n - 1) / newnj * newnj;
    if (k != n - 1) {
      // As in stats::stl(), the last point uses the window of the last fit
      fit(n - 1, nleft, nright);
      double delta = (ys[n - 1] - ys[k]) / static_cast<double>(n - 1 - k);
      for (int j = k + 1; j < n - 1; ++j) {
        ys[j] = ys[k] + delta * static_cast<double>(j - k);
      }
    }
  }
}

// Loess smoothing of y (length n) into ys, evaluated every njump points with
// linear interpolation between. res is workspace of at least length n.
void stless(const double* y, int n, int len, int ideg, int njump, bool use_rw,
            const double* rw, double* ys, double* res) {
  if (n < 2) {
    ys[0] = y[0];
    return;
  }
  loess_scan(n, len, njump, ys, [&](int i, int nleft, int nright) {
    if (!stlest(y, n, len, ideg, static_cast<double>(i + 1), &ys[i], nleft,
                nright, res, use_rw, rw)) {
      ys[i] = y[i];
    }
  });
}

// Moving average of x (length n) with window len, giving n - len + 1 values.
void stlma(const double* x, int n, int len, double* ave) {
  double flen = static_cast<double>(len), v = 0.;
  for (int i = 0; i < len; ++i) v += x[i];
  ave[0] = v / flen;
  int newn = n - len + 1;
  for (int j = 1, k = len, m = 0; j < newn; ++j, ++k, ++m) {
    v += x[k] - x[m];
    ave[j] = v / flen;
  }
}

// Low-pass filter: MA(np), MA(np), MA(3). x has length n, trend gets n-2np+2.
void stlfts(const double* x, int n, int np, double* trend, double* work) {
  stlma(x, n, np, trend);
  stlma(trend, n - np + 1, np, work);
  stlma(work, n - 2 * np + 2, 3, trend);
}

// Cycle-subseries smoothing of y (length n), extended by one period at each
// end, into season (length n + 2 np).
void stlss(const double* y, int n, int np, int ns, int isdeg, int nsjump,
           bool use_rw, const double* rw, double* season, double* work1,
           double* work2, double* work3, double* work4) {
  for (int j = 0; j < np; ++j) {
    int k = (n - (j + 1)) / np + 1;
    for (int i = 0; i < k; ++i) work1[i] = y[i * np + j];
    if (use_rw) {
      for (int i = 0; i < k; ++i) work3[i] = rw[i * np + j];
    }
    stless(work1, k, ns, isdeg, nsjump, use_rw, work3, &work2[1], work4);
    int nright = std::min(ns, k);
    if (!stlest(work1, k, ns, isdeg, 0., work2, 1, nright, work4, use_rw,
                work3)) {
      work2[0] = work2[1];
    }
    int nleft = std::max(1, k - ns + 1);
    if (!stlest(work1, k, ns, isdeg, static_cast<double>(k + 1), &work2[k + 1],
                nleft, k, work4, use_rw, work3)) {
      work2[k + 1] = work2[k];
    }
    for (int m = 0; m < k + 2; ++m) season[m * np + j] = work2[m];
  }
}

// Periodic cycle-subseries "smoothing": the (weighted) mean of each
// cycle-subseries, repeated over the extended length n + 2 np.
void stlss_periodic(const double* y, int n, int np, bool use_rw,
                    const double* rw, double* season) {
  for (int j = 0; j < np; ++j) {
    double sw = 0., swy = 0., sy = 0.;
    int k = 0;
    for (int i = j; i < n; i += np, ++k) {
      double w = use_rw ? rw[i] : 1.;
      sw += w;
      swy += w * y[i];
      sy += y[i];
    }
    double mean = (sw > 0.) ? swy / sw : sy / k;
    for (int m = j; m < n + 2 * np; m += np) season[m] = mean;
  }
}

// Remove the fixed pattern of period np from x (length n): the (weighted) mean
// of each cycle-subseries, less the average of these means. This is the
// periodic seasonal smoother followed by the low-pass filter, which reduces to
// the average of the means for a periodic series, computed directly.
// means is workspace of at least length np.
void remove_fixed_pattern(double* x, int n, int np, bool use_rw,
                          const double* rw, std::vector<double>& means) {
  double total = 0.;
  for (int j = 0; j < np; ++j) {
    double sw = 0., swx = 0., sx = 0.;
    int k = 0;
    for (int i = j; i < n; i += np, ++k) {
      double w = use_rw ? rw[i] : 1.;
      sw += w;
      swx += w * x[i];
      sx += x[i];
    }
    means[j] = (sw > 0.) ? swx / sw : sx / k;
    total += means[j];
  }
  total /= np;
  for (int j = 0; j < np; ++j) {
    double m = means[j] - total;
    for (int i = j; i < n; i += np) x[i] -= m;
  }
}

// Robustness weights: Tukey's biweight of residuals scaled by 6 * MAD.
void stlrwt(const double* y, int n, const double* fit, double* rw,
            std::vector<double>& abs_res) {
  for (int i = 0; i < n; ++i) abs_res[i] = std::fabs(y[i] - fit[i]);
  int mid0 = n / 2;              // 0-indexed n/2 + 1
  int mid1 = n - (n / 2 + 1);    // 0-indexed n - mid0
  std::nth_element(abs_res.begin(), abs_res.begin() + mid0, abs_res.begin() + n);
  double m0 = abs_res[mid0];
  std::nth_element(abs_res.begin(), abs_res.begin() + mid1, abs_res.begin() + mid0);
  double m1 = (mid1 == mid0) ? m0 : abs_res[mid1];
  double cmad = (m0 + m1) * 3., c9 = cmad * .999, c1 = cmad * .001;
  for (int i = 0; i < n; ++i) {
    double r = std::fabs(y[i] - fit[i]);
    if (r <= c1) {
      rw[i] = 1.;
    } else if (r <= c9) {
      double d = 1. - (r / cmad) * (r / cmad);
      rw[i] = d * d;
    } else {
      rw[i] = 0.;
    }
  }
}


// Workspace shared by the smoothers, each of length n + 2 * max period.
struct workspace {
  std::vector<double> w1, w2, w3, w4, w5;
  explicit workspace(int len) : w1(len), w2(len), w3(len), w4(len), w5(len) {}
};

// Seasonal smoother: steps 2-4 of STL's inner loop. Smooths the
// cycle-subseries of x (length n), removes their low-frequency variation with
// the low-pass filter, and writes the seasonal component to out (length n). x
// and out may not alias the workspace.
void seasonal_smooth(const season_spec& s, const double* x, int n, bool use_rw,
                     const double* rw, double* out, workspace& ws) {
  // Step 2: cycle-subseries smoothing
  if (s.periodic) {
    stlss_periodic(x, n, s.np, use_rw, rw, ws.w2.data());
  } else {
    stlss(x, n, s.np, s.ns, s.isdeg, s.nsjump, use_rw, rw, ws.w2.data(),
          ws.w3.data(), ws.w4.data(), ws.w5.data(), ws.w1.data());
  }
  // Step 3: low-pass filtering of smoothed cycle-subseries
  stlfts(ws.w2.data(), n + 2 * s.np, s.np, ws.w3.data(), ws.w1.data());
  stless(ws.w3.data(), n, s.nl, s.ildeg, s.nljump, false, ws.w4.data(),
         ws.w1.data(), ws.w5.data());
  // Step 4: detrending of smoothed cycle-subseries
  for (int i = 0; i < n; ++i) out[i] = ws.w2[s.np + i] - ws.w1[i];
}

// The current estimate of each component for one series being decomposed.
struct components {
  std::vector<double> trend;
  std::vector<std::vector<double>> season;
  components(int n, int nseas)
      : trend(n, 0.), season(nseas, std::vector<double>(n, 0.)) {}
};

// One iteration of the inner loop for the series y.
void inner_step(const double* y, int n, const std::vector<season_spec>& spec,
                int nt, int t_degree, int ntjump, bool use_rw,
                const double* rw, components& comp, std::vector<double>& x,
                std::vector<double>& tmp, workspace& ws) {
  const int nseas = spec.size();
  for (int k = 0; k < nseas; ++k) {
    // Step 1: detrend (and remove the other seasonal components)
    for (int i = 0; i < n; ++i) x[i] = y[i] - comp.trend[i];
    for (int j = 0; j < nseas; ++j) {
      if (j == k) continue;
      for (int i = 0; i < n; ++i) x[i] -= comp.season[j][i];
    }
    // Steps 2-4: seasonal smoothing
    seasonal_smooth(spec[k], x.data(), n, use_rw, rw, comp.season[k].data(), ws);
    // A longer seasonal period can represent any fixed pattern it shares with
    // a shorter one: a fixed pattern whose period is their greatest common
    // divisor (e.g. a daily pattern within a weekly one). Just as the low-pass
    // filter removes the trend from each seasonal component, remove such
    // shared patterns from the longer period's component, so they belong to
    // the shorter one. This is a projection, so it removes nothing that the
    // shorter seasonal component cannot represent, but without it the
    // decomposition is not unique and backfitting does not converge.
    for (int j = 0; j < k; ++j) {
      int g = gcd(spec[j].np, spec[k].np);
      if (g > 1) remove_fixed_pattern(comp.season[k].data(), n, g, use_rw, rw, tmp);
    }
  }
  // Step 5: deseasonalising
  for (int i = 0; i < n; ++i) {
    x[i] = y[i];
    for (int k = 0; k < nseas; ++k) x[i] -= comp.season[k][i];
  }
  // Step 6: trend smoothing
  stless(x.data(), n, nt, t_degree, ntjump, use_rw, rw, comp.trend.data(),
         ws.w3.data());
}

// Largest change in a component relative to its range, as in the convergence
// criterion of the robustness iterations in Cleveland et al.'s stlez.
double relative_change(const std::vector<double>& prev,
                       const std::vector<double>& cur) {
  double mx = cur[0], mn = cur[0], dif = 0.;
  for (std::size_t i = 0; i < cur.size(); ++i) {
    mx = std::max(mx, cur[i]);
    mn = std::min(mn, cur[i]);
    dif = std::max(dif, std::fabs(cur[i] - prev[i]));
  }
  if (dif == 0.) return 0.;
  return (mx > mn) ? dif / (mx - mn) : R_PosInf;
}

// Weighted least squares of e on the columns of E (n x p, column-major) with
// weights w, by modified Gram-Schmidt. Columns that are (numerically) linearly
// dependent on earlier columns are aliased: their coefficient is NA.
std::vector<double> wls(const std::vector<double>& E, const std::vector<double>& e,
                        const std::vector<double>& w, int n, int p) {
  std::vector<double> Q(static_cast<std::size_t>(n) * p), R(p * p, 0.), qty(p, 0.);
  std::vector<bool> keep(p, false);
  std::vector<double> sw(n);
  for (int i = 0; i < n; ++i) sw[i] = std::sqrt(w[i]);
  for (int j = 0; j < p; ++j) {
    double* q = &Q[static_cast<std::size_t>(j) * n];
    double norm0 = 0.;
    for (int i = 0; i < n; ++i) {
      q[i] = sw[i] * E[static_cast<std::size_t>(j) * n + i];
      norm0 += q[i] * q[i];
    }
    for (int l = 0; l < j; ++l) {
      if (!keep[l]) continue;
      const double* ql = &Q[static_cast<std::size_t>(l) * n];
      double r = 0.;
      for (int i = 0; i < n; ++i) r += ql[i] * q[i];
      R[l * p + j] = r;
      for (int i = 0; i < n; ++i) q[i] -= r * ql[i];
    }
    double norm = 0.;
    for (int i = 0; i < n; ++i) norm += q[i] * q[i];
    // Tolerance as in lm()
    if (norm0 <= 0. || std::sqrt(norm) <= 1e-7 * std::sqrt(norm0)) continue;
    keep[j] = true;
    norm = std::sqrt(norm);
    R[j * p + j] = norm;
    for (int i = 0; i < n; ++i) q[i] /= norm;
    double r = 0.;
    for (int i = 0; i < n; ++i) r += q[i] * sw[i] * e[i];
    qty[j] = r;
  }
  std::vector<double> beta(p, NA_REAL);
  for (int j = p - 1; j >= 0; --j) {
    if (!keep[j]) continue;
    double b = qty[j];
    for (int l = j + 1; l < p; ++l) {
      if (keep[l]) b -= R[j * p + l] * beta[l];
    }
    beta[j] = b / R[j * p + j];
  }
  return beta;
}

}  // namespace

// STL decomposition of y with any number of seasonal components and linear
// regression terms.
//
// Regression coefficients are estimated by double residual regression
// (Speckman 1988): with the robustness weights fixed, the inner loop is a
// linear smoother, so it is applied in lockstep to y and to each column of
// xreg, and the coefficients come from the weighted regression of y's
// remainder on the columns' remainders. By linearity the components are then
// those of y - xreg %*% beta.
//
// The inner loop runs `inner` iterations, or if tol > 0, at most `inner`
// iterations, stopping once no component (of any series) changes by more than
// tol relative to its range.
[[cpp11::register]]
cpp11::writable::list stl_cpp(cpp11::doubles y, cpp11::doubles_matrix<> xreg,
                              cpp11::integers period,
                              cpp11::integers s_window, cpp11::integers s_degree,
                              cpp11::integers s_jump, cpp11::logicals s_periodic,
                              int t_window, int t_degree, int t_jump,
                              cpp11::integers l_window, cpp11::integers l_degree,
                              cpp11::integers l_jump, int inner, int outer,
                              double tol) {
  const int n = y.size();
  const int nseas = period.size();
  const int p = xreg.ncol();
  if (s_window.size() != nseas || s_degree.size() != nseas ||
      s_jump.size() != nseas || s_periodic.size() != nseas ||
      l_window.size() != nseas || l_degree.size() != nseas ||
      l_jump.size() != nseas) {
    cpp11::stop("All seasonal arguments must have the same length as `period`.");
  }
  if (p > 0 && xreg.nrow() != n) {
    cpp11::stop("`xreg` must have one row for each observation.");
  }

  std::vector<season_spec> spec(nseas);
  int max_np = 0;
  for (int k = 0; k < nseas; ++k) {
    spec[k].np = std::max(2, static_cast<int>(period[k]));
    spec[k].ns = odd_window(s_window[k]);
    spec[k].isdeg = s_degree[k];
    spec[k].nsjump = std::max(1, static_cast<int>(s_jump[k]));
    spec[k].periodic = static_cast<bool>(s_periodic[k]);
    spec[k].nl = odd_window(l_window[k]);
    spec[k].ildeg = l_degree[k];
    spec[k].nljump = std::max(1, static_cast<int>(l_jump[k]));
    if (n <= 2 * spec[k].np) {
      cpp11::stop("The series must contain more than two seasonal periods.");
    }
    max_np = std::max(max_np, spec[k].np);
  }
  const int nt = odd_window(t_window);
  const int ntjump = std::max(1, t_jump);
  const bool converge = tol > 0.;
  // Without seasonal components the trend is smoothed from the series itself,
  // so further inner iterations would repeat the first.
  if (nseas == 0) inner = std::min(inner, 1);

  // The series to decompose: y, then each column of xreg
  std::vector<std::vector<double>> series(1 + p);
  series[0].assign(y.begin(), y.end());
  for (int j = 0; j < p; ++j) {
    series[1 + j].resize(n);
    for (int i = 0; i < n; ++i) series[1 + j][i] = xreg(i, j);
  }
  std::vector<components> comp(1 + p, components(n, nseas));
  std::vector<components> prev(converge ? 1 + p : 0, components(n, nseas));

  std::vector<double> rw(n, 1.), fit(n), abs_res(n), x(n), tmp(n);
  std::vector<double> E(static_cast<std::size_t>(n) * p), e(n), beta(p, NA_REAL);
  workspace ws(n + 2 * max_np);
  cpp11::writable::integers iterations;

  bool use_rw = false;
  for (int o = 0;; ++o) {
    // Inner loop, applied to each series in lockstep
    int it = 0;
    while (it < inner) {
      if (converge) prev = comp;
      for (int c = 0; c <= p; ++c) {
        inner_step(series[c].data(), n, spec, nt, t_degree, ntjump, use_rw,
                   rw.data(), comp[c], x, tmp, ws);
      }
      ++it;
      if (converge) {
        double change = 0.;
        for (int c = 0; c <= p; ++c) {
          change = std::max(change, relative_change(prev[c].trend, comp[c].trend));
          for (int k = 0; k < nseas; ++k) {
            change = std::max(change, relative_change(prev[c].season[k], comp[c].season[k]));
          }
        }
        if (change <= tol) break;
      }
    }
    iterations.push_back(it);

    // Regression on the remainders, and the fitted values
    for (int i = 0; i < n; ++i) {
      fit[i] = comp[0].trend[i];
      for (int k = 0; k < nseas; ++k) fit[i] += comp[0].season[k][i];
    }
    if (p > 0) {
      for (int i = 0; i < n; ++i) e[i] = series[0][i] - fit[i];
      for (int j = 0; j < p; ++j) {
        const components& cx = comp[1 + j];
        for (int i = 0; i < n; ++i) {
          double f = cx.trend[i];
          for (int k = 0; k < nseas; ++k) f += cx.season[k][i];
          E[static_cast<std::size_t>(j) * n + i] = series[1 + j][i] - f;
        }
      }
      beta = wls(E, e, rw, n, p);
      for (int j = 0; j < p; ++j) {
        if (ISNAN(beta[j])) continue;
        for (int i = 0; i < n; ++i) fit[i] += beta[j] * E[static_cast<std::size_t>(j) * n + i];
      }
    }

    if (o >= outer) break;
    // Outer loop: update robustness weights
    stlrwt(series[0].data(), n, fit.data(), rw.data(), abs_res);
    use_rw = true;
  }
  if (outer <= 0) std::fill(rw.begin(), rw.end(), 1.);

  // Components of y - xreg %*% beta
  components& out = comp[0];
  for (int j = 0; j < p; ++j) {
    if (ISNAN(beta[j])) continue;
    const components& cx = comp[1 + j];
    for (int i = 0; i < n; ++i) {
      out.trend[i] -= beta[j] * cx.trend[i];
      for (int k = 0; k < nseas; ++k) out.season[k][i] -= beta[j] * cx.season[k][i];
    }
  }

  cpp11::writable::list seasonal(nseas);
  for (int k = 0; k < nseas; ++k) {
    seasonal[k] = cpp11::writable::doubles(out.season[k].begin(), out.season[k].end());
  }
  using namespace cpp11::literals;
  return cpp11::writable::list({
    "seasonal"_nm = seasonal,
    "trend"_nm = cpp11::writable::doubles(out.trend.begin(), out.trend.end()),
    "coefficients"_nm = cpp11::writable::doubles(beta.begin(), beta.end()),
    "weights"_nm = cpp11::writable::doubles(rw.begin(), rw.end()),
    "iterations"_nm = iterations
  });
}
