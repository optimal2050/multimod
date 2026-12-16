#include "multimod/presolve.h"

#include <algorithm>
#include <cmath>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <limits>
#include <map>
#include <numeric>
#include <stdexcept>
#include <utility>
#include <string>

namespace multimod {

namespace {

// per-column flags of one pass
constexpr uint8_t ENDPOINT1 = 1;  // appears once among the pass's endpoints
constexpr uint8_t ENDPOINT2 = 2;  // appears more than once
constexpr uint8_t SEEN_X = 4;     // already chosen as x in this pass
constexpr uint8_t IS_Y = 8;       // a reference of a kept candidate
constexpr uint8_t IS_X = 16;      // an eliminated column of a kept candidate
constexpr uint8_t THIS_PASS = 32; // eliminated in this pass (for the row update)

// per-record flags
constexpr uint8_t KEEP = 1;
constexpr uint8_t PICK_U = 2;

}  // namespace

PresolveMap presolve_map(Scan& scan, const std::vector<uint8_t>& candidate, const std::vector<uint8_t>& is_int,
                         const double* col_lo, const double* col_up, int max_pass, double tol, int threads,
                         const std::function<void(const std::string&)>& log, const int* sense, const double* rhs) {
  (void)threads;
  // single-entry rows are turned into column bounds when the senses and the
  // right-hand sides are given
  const bool singles = sense != nullptr && rhs != nullptr;
  const int64_t nrow = scan.nrow(), ncol = scan.ncol();
  if (!candidate.empty() && static_cast<int64_t>(candidate.size()) != nrow) throw std::runtime_error("candidate mask does not match the row count");
  if (!is_int.empty() && static_cast<int64_t>(is_int.size()) != ncol) throw std::runtime_error("integer mask does not match the column count");
  auto integer = [&](int32_t c) { return !is_int.empty() && is_int[c - 1]; };

  PresolveMap M;
  M.col_lo.assign(col_lo, col_lo + ncol);
  M.col_up.assign(col_up, col_up + ncol);
  M.nnz.assign(scan.col_counts().begin(), scan.col_counts().end());
  std::vector<double>& clo = M.col_lo;
  std::vector<double>& cup = M.col_up;
  std::vector<int64_t>& nnz = M.nnz;

  // The tracked entries of the candidate rows, each row a record over a
  // contiguous run of entries in ascending column order. The scan's blocks
  // are counted first, so the arrays are allocated once at their final
  // size, then copied block by block, each block freed as it is consumed.
  int64_t n_entries = 0, n_rows = 0;
  for (size_t b = 0; b < scan.blocks(); ++b) {
    const std::vector<int32_t>& br = scan.block_row(b);
    for (size_t k = 0, ne = br.size(); k < ne;) {
      int32_t r = br[k];
      size_t e = k;
      while (e < ne && br[e] == r) ++e;
      if (candidate.empty() || (candidate[r - 1] && candidate[r - 1] != 3)) { n_entries += static_cast<int64_t>(e - k); ++n_rows; }
      k = e;
    }
  }
  if (n_entries > static_cast<int64_t>(std::numeric_limits<uint32_t>::max())) throw std::runtime_error("too many tracked entries");
  std::vector<int32_t> scol(static_cast<size_t>(n_entries));
  std::vector<double> sx(static_cast<size_t>(n_entries));
  std::vector<uint32_t> rstart; rstart.reserve(static_cast<size_t>(n_rows));
  std::vector<int32_t> rid; rid.reserve(static_cast<size_t>(n_rows));
  std::vector<int8_t> rlen; rlen.reserve(static_cast<size_t>(n_rows));
  // 1: a row a doubleton may drop; 2: a row only a single entry may drop
  std::vector<uint8_t> rkind; rkind.reserve(static_cast<size_t>(n_rows));
  size_t w = 0;
  bool sorted = true;
  for (size_t b = 0; b < scan.blocks(); ++b) {
    const std::vector<int32_t>& br = scan.block_row(b);
    const std::vector<int32_t>& bc = scan.block_col(b);
    const std::vector<double>& bx = scan.block_x(b);
    for (size_t k = 0, ne = br.size(); k < ne;) {
      int32_t r = br[k];
      size_t e = k;
      while (e < ne && br[e] == r) ++e;
      if (candidate.empty() || (candidate[r - 1] && candidate[r - 1] != 3)) {
        if (e - k > 127) throw std::runtime_error("a tracked row has more than 127 entries");
        if (!rid.empty() && rid.back() > r) sorted = false;
        rstart.push_back(static_cast<uint32_t>(w));
        rid.push_back(r);
        rlen.push_back(static_cast<int8_t>(e - k));
        rkind.push_back(candidate.empty() ? 1 : candidate[r - 1]);
        for (size_t p = k; p < e; ++p, ++w) { scol[w] = bc[p]; sx[w] = bx[p]; }
      }
      k = e;
    }
    scan.drop_block(b);
  }
  const size_t nr = rid.size();
  if (!sorted) {
    // the chunks did not arrive in row order: order the records, the
    // entries stay where they are
    std::vector<uint32_t> perm(nr);
    std::iota(perm.begin(), perm.end(), 0u);
    std::stable_sort(perm.begin(), perm.end(), [&](uint32_t a, uint32_t b) { return rid[a] < rid[b]; });
    std::vector<uint32_t> s2(nr); std::vector<int32_t> i2(nr); std::vector<int8_t> l2(nr); std::vector<uint8_t> k2(nr);
    for (size_t t = 0; t < nr; ++t) { s2[t] = rstart[perm[t]]; i2[t] = rid[perm[t]]; l2[t] = rlen[perm[t]]; k2[t] = rkind[perm[t]]; }
    rstart.swap(s2); rid.swap(i2); rlen.swap(l2); rkind.swap(k2);
  }

  std::vector<uint8_t> cflag(static_cast<size_t>(ncol), 0);
  std::vector<uint8_t> rflag(nr, 0);
  std::vector<uint8_t> elim_col(static_cast<size_t>(ncol), 0), dropped_row(static_cast<size_t>(nrow), 0);
  // rows given as met by their fixed columns leave as they are
  if (singles) for (size_t r = 0; r < candidate.size(); ++r) if (candidate[r] == 3) dropped_row[r] = 1;
  std::vector<int32_t> step_ref(static_cast<size_t>(ncol), 0);
  std::vector<double> step_coef(static_cast<size_t>(ncol), 1.0);
  // what the fixed columns moved to the right-hand side of each row
  std::vector<double> shift;
  if (singles) shift.assign(static_cast<size_t>(nrow), 0.0);

  auto endpoints = [&](size_t t, int32_t& u, double& au, int32_t& v, double& av) {
    uint32_t a = rstart[t];
    u = scol[a]; au = sx[a]; v = scol[a + 1]; av = sx[a + 1];
  };
  auto pref = [&](int32_t x, int32_t other) {
    return (integer(x) ? 0 : 4) + ((cflag[x - 1] & ENDPOINT2) ? 0 : 2) + (nnz[x - 1] <= nnz[other - 1] ? 1 : 0);
  };

  // a doubleton needs a zero right-hand side, also after the fixed columns
  auto dbl = [&](size_t t) {
    return rlen[t] == 2 && rkind[t] == 1 && (!singles || std::fabs(shift[rid[t] - 1]) <= tol);
  };
  // a column whose bounds meet (within the tolerance the writer applies) is
  // eliminated at that value
  auto fix = [&](int32_t x, int pass) {
    double lo = clo[x - 1], up = cup[x - 1];
    if (!std::isfinite(lo) || !std::isfinite(up)) return false;
    if (lo != up) {
      if (std::fabs(lo - up) > 1e-9 * std::max({1.0, std::fabs(lo), std::fabs(up)})) return false;
      lo = 0.5 * (lo + up);
      clo[x - 1] = lo; cup[x - 1] = lo;
    }
    M.el_col.push_back(x); M.el_ref.push_back(0); M.el_coef.push_back(0.0); M.el_cst.push_back(lo);
    M.el_pass.push_back(pass);
    elim_col[x - 1] = 1;
    cflag[x - 1] |= THIS_PASS;
    step_ref[x - 1] = x; step_coef[x - 1] = 0.0;
    return true;
  };

  // the tracked rows after a pass: eliminated columns moved to their
  // reference and scaled (a column fixed at zero scales its entries to
  // zero), entries on one column merged, entries within the tolerance
  // dropped; the merges reduce the column counts. `n_new`: the eliminations
  // of the pass, the last records of the map.
  auto recompute = [&](int64_t n_new) {
    int64_t gone_total = 0;
    for (size_t t = 0; t < nr; ++t) {
      int len = rlen[t];
      if (len <= 0) continue;
      uint32_t a = rstart[t];
      bool remap = false;
      for (int p = 0; p < len; ++p) {
        int32_t c = scol[a + p];
        if (cflag[c - 1] & THIS_PASS) {
          // a fixed column's entry moves to the right-hand side
          if (singles && step_ref[c - 1] == c) shift[rid[t] - 1] -= sx[a + p] * clo[c - 1];
          sx[a + p] *= step_coef[c - 1];
          scol[a + p] = step_ref[c - 1];
          remap = true;
        }
      }
      if (remap) {
        for (int p = 1; p < len; ++p) {
          int32_t c = scol[a + p]; double v = sx[a + p];
          int q = p;
          while (q > 0 && scol[a + q - 1] > c) { scol[a + q] = scol[a + q - 1]; sx[a + q] = sx[a + q - 1]; --q; }
          scol[a + q] = c; sx[a + q] = v;
        }
      }
      int out = 0;
      for (int p = 0; p < len;) {
        int32_t c = scol[a + p]; double v = sx[a + p];
        int m = 1;
        while (p + m < len && scol[a + p + m] == c) { v += sx[a + p + m]; ++m; }
        if (std::fabs(v) > tol) {
          scol[a + out] = c; sx[a + out] = v; ++out;
          nnz[c - 1] -= m - 1; gone_total += m - 1;
        } else {
          nnz[c - 1] -= m; gone_total += m;
        }
        p += m;
      }
      rlen[t] = static_cast<int8_t>(out);
    }
    if (gone_total > 0 && log) log("  " + std::to_string(gone_total) + " entries merged or cancelled in the tracked rows");
    for (size_t k = M.el_col.size() - static_cast<size_t>(n_new); k < M.el_col.size(); ++k) {
      int32_t x = M.el_col[k];
      cflag[x - 1] &= static_cast<uint8_t>(~THIS_PASS);
      if (M.el_ref[k] == 0) nnz[x - 1] = 0;
    }
  };

  int passes = 0;
  if (singles) {
    // the columns the model's own bounds fix
    int64_t n0 = 0;
    for (int64_t c = 1; c <= ncol; ++c) {
      if (!integer(static_cast<int32_t>(c)) && fix(static_cast<int32_t>(c), 0)) ++n0;
    }
    if (n0 > 0) {
      if (log) log("fixed columns: " + std::to_string(n0) + " eliminated at their value");
      recompute(n0);
    }
  }
  for (int pass = 1; pass <= max_pass; ++pass) {
    if (singles) {
      // a row with one live entry `a*x (=, <=, >=) b` is a bound on x: the
      // bound is taken over and the row dropped. A column the bounds fix is
      // eliminated, and its entries leave the other rows.
      int64_t n_bnd = 0, n_fix = 0;
      for (size_t t = 0; t < nr; ++t) {
        if (rlen[t] != 1) continue;
        uint32_t a = rstart[t];
        int32_t x = scol[a];
        double ax = sx[a];
        if (integer(x) || std::fabs(ax) <= tol) continue;
        if (elim_col[x - 1] && !(cflag[x - 1] & THIS_PASS)) continue;
        int32_t r = rid[t];
        double b = (rhs[r - 1] + shift[r - 1]) / ax;
        int s = sense[r - 1];
        if (ax < 0 && s != 0) s = 3 - s;
        if (s == 0 || s == 2) clo[x - 1] = std::max(clo[x - 1], b);
        if (s == 0 || s == 1) cup[x - 1] = std::min(cup[x - 1], b);
        M.rb_row.push_back(r); M.rb_col.push_back(x); M.rb_coef.push_back(ax);
        dropped_row[r - 1] = 1;
        rlen[t] = -1;
        nnz[x - 1] -= 1;
        ++n_bnd;
        if (!elim_col[x - 1] && fix(x, pass)) ++n_fix;
      }
      if (n_bnd > 0) {
        passes = pass;
        if (log) log("single-entry rows pass " + std::to_string(pass) + ": " + std::to_string(n_bnd) +
                     " rows turned into bounds, " + std::to_string(n_fix) + " columns fixed");
      }
      if (n_fix > 0) { recompute(n_fix); continue; }
    }
    // the candidates: rows with exactly two live entries. How often each
    // column is an endpoint decides which end is eliminated.
    int64_t ncand = 0;
    for (size_t t = 0; t < nr; ++t) {
      if (!dbl(t)) continue;
      ++ncand;
      int32_t u, v; double au, av;
      endpoints(t, u, au, v, av);
      for (int32_t c : {u, v}) {
        uint8_t& f = cflag[c - 1];
        f = (f & ENDPOINT1) ? static_cast<uint8_t>(f | ENDPOINT2) : static_cast<uint8_t>(f | ENDPOINT1);
      }
    }
    if (ncand == 0) break;
    // choose x (eliminated) and y (kept) per candidate; keep the first
    // candidate of each x, then no x that is another's y, then no y that is
    // another's x, in row order
    for (size_t t = 0; t < nr; ++t) {
      if (!dbl(t)) continue;
      int32_t u, v; double au, av;
      endpoints(t, u, au, v, av);
      bool pick_u = pref(u, v) >= pref(v, u);
      int32_t x = pick_u ? u : v, y = pick_u ? v : u;
      double ax = pick_u ? au : av;
      uint8_t f = pick_u ? PICK_U : 0;
      if (!integer(x) && ax != 0 && !(cflag[x - 1] & SEEN_X)) {
        f |= KEEP;
        cflag[x - 1] |= SEEN_X;
        cflag[y - 1] |= IS_Y;
      }
      rflag[t] = f;
    }
    for (size_t t = 0; t < nr; ++t) {
      if (!dbl(t) || !(rflag[t] & KEEP)) continue;
      int32_t u, v; double au, av;
      endpoints(t, u, au, v, av);
      int32_t x = (rflag[t] & PICK_U) ? u : v;
      if (cflag[x - 1] & IS_Y) rflag[t] &= static_cast<uint8_t>(~KEEP); else cflag[x - 1] |= IS_X;
    }
    for (size_t t = 0; t < nr; ++t) {
      if (!dbl(t) || !(rflag[t] & KEEP)) continue;
      int32_t u, v; double au, av;
      endpoints(t, u, au, v, av);
      int32_t y = (rflag[t] & PICK_U) ? v : u;
      if (cflag[y - 1] & IS_X) rflag[t] &= static_cast<uint8_t>(~KEEP);
    }
    // apply: bounds of x carried onto y, the elimination recorded, the row
    // dropped, the column counts moved
    int64_t n_el = 0;
    for (size_t t = 0; t < nr; ++t) {
      if (!dbl(t)) continue;
      int32_t u, v; double au, av;
      endpoints(t, u, au, v, av);
      // the per-pass flags of the endpoints are cleared as they are visited
      cflag[u - 1] &= static_cast<uint8_t>(~(ENDPOINT1 | ENDPOINT2 | SEEN_X | IS_Y | IS_X));
      cflag[v - 1] &= static_cast<uint8_t>(~(ENDPOINT1 | ENDPOINT2 | SEEN_X | IS_Y | IS_X));
      if (!(rflag[t] & KEEP)) continue;
      bool pick_u = rflag[t] & PICK_U;
      int32_t x = pick_u ? u : v, y = pick_u ? v : u;
      double ax = pick_u ? au : av, ay = pick_u ? av : au;
      double cf = -ay / ax;
      double lo_y = cf > 0 ? clo[x - 1] / cf : cup[x - 1] / cf;
      double up_y = cf > 0 ? cup[x - 1] / cf : clo[x - 1] / cf;
      clo[y - 1] = std::max(clo[y - 1], lo_y);
      cup[y - 1] = std::min(cup[y - 1], up_y);
      M.el_col.push_back(x); M.el_ref.push_back(y); M.el_coef.push_back(cf); M.el_cst.push_back(0.0);
      M.el_pass.push_back(pass);
      elim_col[x - 1] = 1;
      cflag[x - 1] |= THIS_PASS;
      dropped_row[rid[t] - 1] = 1;
      rlen[t] = -1;
      step_ref[x - 1] = y; step_coef[x - 1] = cf;
      // the eliminated column's other entries move to the target, and the
      // target loses its own entry in the dropped row
      nnz[y - 1] += nnz[x - 1] - 2;
      nnz[x - 1] = 0;
      ++n_el;
    }
    if (n_el == 0) break;
    passes = pass;
    if (log) log("doubletons pass " + std::to_string(pass) + ": " + std::to_string(n_el) + " columns and rows eliminated");
    recompute(n_el);
  }
  M.passes = passes;

  // resolve every eliminated column to a kept one (chains over passes)
  std::vector<int32_t> final_ref(static_cast<size_t>(ncol));
  std::iota(final_ref.begin(), final_ref.end(), 1);
  std::vector<double> final_coef(static_cast<size_t>(ncol), 1.0);
  std::map<int32_t, std::pair<int32_t, double>> fx;
  for (size_t k = M.el_col.size(); k-- > 0;) {
    int32_t x = M.el_col[k], y = M.el_ref[k];
    // a fixed column has no reference, and neither has one that resolves to
    // it: its coefficient is the value
    if (y == 0) {
      final_ref[x - 1] = 0; final_coef[x - 1] = M.el_cst[k];
      if (M.el_cst[k] != 0.0) fx[x] = std::make_pair(x, 1.0);
      continue;
    }
    if (final_ref[y - 1] == 0) {
      final_ref[x - 1] = 0; final_coef[x - 1] = M.el_coef[k] * final_coef[y - 1];
      auto it = fx.find(y);
      if (it != fx.end()) fx[x] = std::make_pair(it->second.first, M.el_coef[k] * it->second.second);
      continue;
    }
    final_ref[x - 1] = final_ref[y - 1];
    final_coef[x - 1] = M.el_coef[k] * final_coef[y - 1];
  }
  for (const auto& kv : fx) {
    M.fx_col.push_back(kv.first); M.fx_root.push_back(kv.second.first); M.fx_mult.push_back(kv.second.second);
  }
  M.bound_row.assign(static_cast<size_t>(nrow), 0);
  for (int32_t r : M.rb_row) M.bound_row[r - 1] = 1;
  M.ref.assign(static_cast<size_t>(ncol), 0);
  M.coef.assign(static_cast<size_t>(ncol), 1.0);
  M.jred.assign(static_cast<size_t>(ncol), 0);
  int32_t nj = 0;
  for (int64_t c = 0; c < ncol; ++c) {
    if (elim_col[c]) { M.ref[c] = final_ref[c]; M.coef[c] = final_coef[c]; }
    else M.jred[c] = ++nj;
    // bounds equal within the tolerance (from separate >= and <= rows, crossed
    // or not by rounding) become one fixed value: solvers reject lo > up exactly
    if (std::isfinite(clo[c]) && std::isfinite(cup[c]) && clo[c] != cup[c] &&
        std::fabs(clo[c] - cup[c]) <= 1e-9 * std::max({1.0, std::fabs(clo[c]), std::fabs(cup[c])})) {
      double v = 0.5 * (clo[c] + cup[c]);
      clo[c] = v;
      cup[c] = v;
    }
    if (clo[c] > cup[c] + 1e-9 * std::max(1.0, std::fabs(clo[c]))) ++M.crossing;
  }
  M.ired.assign(static_cast<size_t>(nrow), 0);
  int32_t ni = 0;
  for (int64_t r = 0; r < nrow; ++r) if (!dropped_row[r]) M.ired[r] = ++ni;
  return M;
}

}  // namespace multimod
