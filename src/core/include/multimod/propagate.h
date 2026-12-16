// Columns that the rows fix, found by propagating bounds over the spooled
// entries: with every other column of a row at the bound that helps it, a
// row leaves each of its columns an interval; where that interval closes on
// the column's own bound, or on itself, the column has one value. A row
// whose terms can only meet it at their bounds (a forcing row) fixes all its
// columns this way, and so does a row whose other columns are fixed. Rows of
// any length take part: only totals per row are held, the entries are read
// from the sink, twice per pass, until a pass fixes nothing.
#pragma once
#include <cstdint>
#include <vector>

#include "multimod/mps.h"

namespace multimod {

struct Propagation {
  // the column bounds, equal where a column was fixed, otherwise as given
  std::vector<double> col_lo, col_up;
  // 1 for a row all of whose columns are fixed at values that meet it: it
  // states nothing any more
  std::vector<uint8_t> met;
  int64_t rows_met = 0;
  int64_t fixed = 0;      // columns fixed
  int64_t crossing = 0;   // columns whose interval a row contradicts (left alone)
  int passes = 0;
};

// `sink`: closed, holding the raw entries of the full LP. `sense` (0 ==,
// 1 <=, 2 >=) and `rhs` per row; `is_int` (may be null) marks the columns
// left alone. An interval closes when its width is within `rel` times the
// terms of the row that gives it: rounding, not data.
Propagation propagate(const Sink& sink, int64_t nrow, int64_t ncol, const int* sense, const double* rhs,
                      const double* col_lo, const double* col_up, const uint8_t* is_int,
                      int max_pass, double rel);

}  // namespace multimod
