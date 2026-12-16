#include "multimod/propagate.h"

#include <algorithm>
#include <cmath>
#include <limits>
#include <stdexcept>

namespace multimod {

Propagation propagate(const Sink& sink, int64_t nrow, int64_t ncol, const int* sense, const double* rhs,
                      const double* col_lo, const double* col_up, const uint8_t* is_int,
                      int max_pass, double rel) {
  if (!sink.closed()) throw std::runtime_error("propagate: the sink is not closed");
  const double inf = std::numeric_limits<double>::infinity();
  Propagation p;
  p.col_lo.assign(col_lo, col_lo + ncol);
  p.col_up.assign(col_up, col_up + ncol);
  std::vector<double>& lo = p.col_lo;
  std::vector<double>& up = p.col_up;
  const size_t nr = static_cast<size_t>(nrow), nc = static_cast<size_t>(ncol);
  // per row: the finite part of its minimal and maximal activity, the number
  // of infinite terms on each side, and the size of its finite terms
  std::vector<double> lf(nr), uf(nr), mag(nr);
  std::vector<int32_t> nl(nr), nu(nr);
  // per column: the tightest interval the rows leave it in this pass, and the
  // rounding allowance of the row that gave each end
  std::vector<double> lo_n(nc), up_n(nc), eps_lo(nc), eps_up(nc);
  auto check = [&](const Entry& e) {
    if (e.row < 0 || e.row >= nrow || e.col < 0 || e.col >= ncol) throw std::runtime_error("propagate: entry outside the LP dimensions");
  };
  for (int pass = 1; pass <= max_pass; ++pass) {
    std::fill(lf.begin(), lf.end(), 0.0);
    std::fill(uf.begin(), uf.end(), 0.0);
    std::fill(mag.begin(), mag.end(), 0.0);
    std::fill(nl.begin(), nl.end(), 0);
    std::fill(nu.begin(), nu.end(), 0);
    for (int b = 0; b < sink.buckets(); ++b) {
      for (const Entry& e : sink.read_bucket_raw(b)) {
        check(e);
        const double a = e.x;
        if (a == 0.0) continue;
        const size_t r = static_cast<size_t>(e.row), c = static_cast<size_t>(e.col);
        const double cmin = a > 0 ? a * lo[c] : a * up[c];
        const double cmax = a > 0 ? a * up[c] : a * lo[c];
        double m = 0.0;
        if (std::isfinite(cmin)) { lf[r] += cmin; m = std::fabs(cmin); } else ++nl[r];
        if (std::isfinite(cmax)) { uf[r] += cmax; m = std::max(m, std::fabs(cmax)); } else ++nu[r];
        mag[r] += m;
      }
    }
    std::fill(lo_n.begin(), lo_n.end(), -inf);
    std::fill(up_n.begin(), up_n.end(), inf);
    std::fill(eps_lo.begin(), eps_lo.end(), 0.0);
    std::fill(eps_up.begin(), eps_up.end(), 0.0);
    for (int b = 0; b < sink.buckets(); ++b) {
      for (const Entry& e : sink.read_bucket_raw(b)) {
        const double a = e.x;
        if (a == 0.0) continue;
        const size_t r = static_cast<size_t>(e.row), c = static_cast<size_t>(e.col);
        if (lo[c] == up[c] || (is_int && is_int[c])) continue;
        const int s = sense[r];
        const double cmin = a > 0 ? a * lo[c] : a * up[c];
        const double cmax = a > 0 ? a * up[c] : a * lo[c];
        const double allow = rel * (std::fabs(rhs[r]) + mag[r]) / std::fabs(a);
        auto upper = [&](double v) { if (v < up_n[c]) { up_n[c] = v; eps_up[c] = allow; } };
        auto lower = [&](double v) { if (v > lo_n[c]) { lo_n[c] = v; eps_lo[c] = allow; } };
        // sum <= rhs: the others at their least leave a x at most this
        if (s != 2 && (nl[r] == 0 || (nl[r] == 1 && !std::isfinite(cmin)))) {
          const double v = (rhs[r] - (lf[r] - (std::isfinite(cmin) ? cmin : 0.0))) / a;
          if (a > 0) upper(v); else lower(v);
        }
        // sum >= rhs: the others at their most leave a x at least this
        if (s != 1 && (nu[r] == 0 || (nu[r] == 1 && !std::isfinite(cmax)))) {
          const double v = (rhs[r] - (uf[r] - (std::isfinite(cmax) ? cmax : 0.0))) / a;
          if (a > 0) lower(v); else upper(v);
        }
      }
    }
    int64_t changed = 0;
    for (size_t c = 0; c < nc; ++c) {
      if (lo[c] == up[c]) continue;
      const bool by_lo = lo_n[c] > lo[c], by_up = up_n[c] < up[c];
      if (!by_lo && !by_up) continue;
      const double l = by_lo ? lo_n[c] : lo[c], u = by_up ? up_n[c] : up[c];
      if (!std::isfinite(l) || !std::isfinite(u)) continue;
      const double eps = std::max(by_lo ? eps_lo[c] : 0.0, by_up ? eps_up[c] : 0.0) +
                         rel * std::max(std::fabs(l), std::fabs(u));
      const double gap = u - l;
      if (gap > eps) continue;
      if (gap < -eps) { ++p.crossing; continue; }
      // the column's own bound where one end is its own, the row's value
      // otherwise; a value that is rounding is zero
      double v = !by_lo ? l : (!by_up ? u : 0.5 * (l + u));
      if (std::fabs(v) <= eps) v = 0.0;
      lo[c] = up[c] = v;
      ++changed;
    }
    p.passes = pass;
    p.fixed += changed;
    if (changed == 0) break;
  }
  // the rows left without a free column: met by the fixed values or not
  std::fill(lf.begin(), lf.end(), 0.0);
  std::fill(mag.begin(), mag.end(), 0.0);
  std::fill(nl.begin(), nl.end(), 0);
  std::fill(nu.begin(), nu.end(), 0);
  for (int b = 0; b < sink.buckets(); ++b) {
    for (const Entry& e : sink.read_bucket_raw(b)) {
      if (e.x == 0.0) continue;
      const size_t r = static_cast<size_t>(e.row), c = static_cast<size_t>(e.col);
      ++nu[r];
      if (lo[c] != up[c]) { ++nl[r]; continue; }
      lf[r] += e.x * lo[c];
      mag[r] += std::fabs(e.x * lo[c]);
    }
  }
  p.met.assign(nr, 0);
  for (size_t r = 0; r < nr; ++r) {
    if (nu[r] == 0 || nl[r] != 0) continue;
    const double v = rhs[r] - lf[r];              // what is left on the right
    const double eps = rel * (std::fabs(rhs[r]) + mag[r]);
    const int s = sense[r];
    const bool ok = s == 0 ? std::fabs(v) <= eps : (s == 1 ? v >= -eps : v <= eps);
    if (ok) { p.met[r] = 1; ++p.rows_met; }
  }
  return p;
}

}  // namespace multimod
