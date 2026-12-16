// The doubleton substitution of the build-time presolve, composed from the
// scan pass: rows `a*x + b*y = 0` eliminate x = -(b/a) y; the small rows are
// recomputed after each pass and the next pass runs on them, until no row
// qualifies. The rules are those of lp_presolve() in R/lp_reduce.R, so the
// reduced LP and the eliminated table are the same.
#pragma once
#include <cstdint>
#include <functional>
#include <string>
#include <vector>

#include "multimod/scan.h"

namespace multimod {

struct PresolveMap {
  // the eliminated columns, in elimination order: x = coef * ref, in `pass`
  std::vector<int32_t> el_col, el_ref, el_pass;
  std::vector<double> el_coef;
  // the value of a column eliminated as fixed (el_ref 0); 0 otherwise
  std::vector<double> el_cst;
  // reduced position of each column / row, 0 when eliminated
  std::vector<int32_t> jred, ired;
  // every eliminated column resolved to a kept one; ref 0 / coef 1 when kept.
  // An eliminated column that resolves to a fixed value has ref 0 and that
  // value in coef
  std::vector<int32_t> ref;
  std::vector<double> coef;
  // the columns that resolve to a nonzero fixed value, ascending: the fixed
  // column each resolves to and the factor, x = fx_mult * fx_root
  std::vector<int32_t> fx_col, fx_root;
  std::vector<double> fx_mult;
  // 1 for a row turned into a bound, per row
  std::vector<uint8_t> bound_row;
  // the single-entry rows turned into bounds: row, its column, its entry
  std::vector<int32_t> rb_row, rb_col;
  std::vector<double> rb_coef;
  // column bounds after tightening
  std::vector<double> col_lo, col_up;
  // column entry counts of the reduced LP
  std::vector<int64_t> nnz;
  // columns whose bounds cross after the substitution (infeasible)
  int64_t crossing = 0;
  int passes = 0;
};

// `candidate` (nrow) marks the rows that may be dropped: equalities with a
// zero right-hand side. `is_int` (ncol) marks the columns that may not be
// eliminated. The scan's tracked entries are taken over and consumed.
// With `sense` (0 ==, 1 <=, 2 >=) and `rhs` (nrow each) a row left with one
// entry becomes a bound on its column and is dropped, and a column the
// bounds fix at one value is eliminated, its entries moving to the
// right-hand sides; `candidate` then holds 1 for the rows a doubleton may
// drop and 2 for the rows only a single entry may drop; 3 marks a row that
// is dropped as it is: all its columns are fixed at values that meet it.
PresolveMap presolve_map(Scan& scan, const std::vector<uint8_t>& candidate, const std::vector<uint8_t>& is_int,
                         const double* col_lo, const double* col_up, int max_pass, double tol, int threads,
                         const std::function<void(const std::string&)>& log,
                         const int* sense = nullptr, const double* rhs = nullptr);

}  // namespace multimod
