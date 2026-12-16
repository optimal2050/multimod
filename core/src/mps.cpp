#include "multimod/mps.h"

#include <algorithm>
#include <cmath>
#include <cstddef>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <limits>
#include <stdexcept>
#include <string>
#include <sys/stat.h>
#include <utility>

#ifdef _WIN32
#include <direct.h>
#define MM_MKDIR(p) _mkdir(p)
#else
#define MM_MKDIR(p) mkdir(p, 0755)
#endif

namespace multimod {

namespace {

void ensure_dir(const std::string& dir) {
  struct stat st;
  if (stat(dir.c_str(), &st) == 0) return;
  if (MM_MKDIR(dir.c_str()) != 0) throw std::runtime_error("cannot create directory " + dir);
}

// A decimal that reads back to the same double. Integers below 1e15 print
// without exponent; otherwise the fewest of 15, 16 or 17 significant digits
// that round-trip (%g drops trailing zeros, so 0.1 stays "0.1"). snprintf is
// available on every macOS target CRAN builds for.
void fmt_num(double v, std::string& out) {
  char buf[64];
  int n = 0;
  if (std::isfinite(v) && v == std::floor(v) && std::fabs(v) < 1e15) {
    n = std::snprintf(buf, sizeof(buf), "%.0f", v);
  } else {
    for (int p = 15; p <= 17; ++p) {
      n = std::snprintf(buf, sizeof(buf), "%.*g", p, v);
      if (p == 17 || std::strtod(buf, nullptr) == v) break;
    }
  }
  if (n > 0) out.append(buf, static_cast<size_t>(n));
}

// Size of a file in bytes, 64-bit on every platform; stat() needs no newer
// macOS target than the rest of the code.
uint64_t file_bytes(const std::string& path) {
#ifdef _WIN32
  struct _stat64 st;
  if (_stat64(path.c_str(), &st) != 0) throw std::runtime_error("cannot stat " + path);
#else
  struct stat st;
  if (stat(path.c_str(), &st) != 0) throw std::runtime_error("cannot stat " + path);
#endif
  return static_cast<uint64_t>(st.st_size);
}

bool is_inf(double v) { return std::isinf(v); }

}  // namespace

Sink::Sink(std::string dir, int buckets, int64_t nrow, int64_t ncol)
    : dir_(std::move(dir)), buckets_(std::max(1, buckets)), nrow_(nrow), ncol_(ncol) {
  ensure_dir(dir_);
  uniform_bounds();
  cap_ = 262144;   // entries per bucket buffer: 4 MB
  open_files();
  counts_.assign(static_cast<size_t>(nrow_), 0);
}

void Sink::uniform_bounds() {
  int64_t per = (ncol_ + buckets_ - 1) / buckets_;
  if (per < 1) per = 1;
  bounds_.assign(buckets_ + 1, ncol_);
  for (int b = 0; b <= buckets_; ++b) bounds_[b] = std::min<int64_t>(ncol_, static_cast<int64_t>(b) * per);
}

int Sink::bucket_of(int64_t c) const {
  // the last boundary not above c
  int b = static_cast<int>(std::upper_bound(bounds_.begin(), bounds_.end(), c) - bounds_.begin()) - 1;
  if (b < 0) b = 0;
  if (b >= buckets_) b = buckets_ - 1;
  return b;
}

void Sink::open_files() {
  files_.assign(buckets_, nullptr);
  buf_.assign(buckets_, {});
  for (int b = 0; b < buckets_; ++b) {
    files_[b] = std::fopen(bucket_path(b).c_str(), "wb");
    if (!files_[b]) throw std::runtime_error("cannot open bucket file " + bucket_path(b));
    buf_[b].reserve(cap_);
  }
}

void Sink::remap(const int* ired, const int* jred, const int* ref, const double* coef,
                 int64_t nrow_red, int64_t ncol_red, double tol, const int64_t* col_nnz) {
  if (!closed_) throw std::runtime_error("close the sink before remapping it");
  if (mapped_ || merge_) throw std::runtime_error("the sink is already mapped");
  int64_t nrow_full = nrow_, ncol_full = ncol_;
  // the raw buckets move aside; the reduced LP is spooled into fresh ones
  std::vector<std::string> raw(buckets_);
  for (int b = 0; b < buckets_; ++b) {
    raw[b] = bucket_path(b) + ".raw";
    std::remove(raw[b].c_str());
    if (std::rename(bucket_path(b).c_str(), raw[b].c_str()) != 0) throw std::runtime_error("cannot rename " + bucket_path(b));
  }
  int old_buckets = buckets_;
  nrow_ = nrow_red; ncol_ = ncol_red;
  if (col_nnz) cut_bounds(col_nnz); else uniform_bounds();
  counts_.assign(static_cast<size_t>(nrow_), 0);
  nnz_ = 0;
  closed_ = false;
  open_files();
  std::vector<Entry> v;
  bool moved = false;
  if (pm_) {
    shift_.assign(static_cast<size_t>(nrow_full), 0.0);
    shift_mag_.assign(static_cast<size_t>(nrow_full), 0.0);
  }
  for (int b = 0; b < old_buckets; ++b) {
    FILE* f = std::fopen(raw[b].c_str(), "rb");
    if (!f) throw std::runtime_error("cannot read " + raw[b]);
    // the size from the file system: ftell() is 32-bit on some platforms
    v.resize(static_cast<size_t>(file_bytes(raw[b]) / sizeof(Entry)));
    if (!v.empty() && std::fread(v.data(), sizeof(Entry), v.size(), f) != v.size()) {
      std::fclose(f);
      throw std::runtime_error("short read on " + raw[b]);
    }
    std::fclose(f);
    std::remove(raw[b].c_str());
    for (const Entry& e : v) {
      if (e.row < 0 || e.row >= nrow_full || e.col < 0 || e.col >= ncol_full) throw std::runtime_error("entry outside the LP dimensions");
      int32_t c = e.col;
      double x = e.x;
      if (jred[c] == 0 && ref[c] == 0) {              // resolves to a fixed value
        if (pm_ && coef[c] != 0.0) {
          shift_[e.row] -= x * coef[c];
          shift_mag_[e.row] += std::fabs(x * coef[c]);
          moved = true;
          if (ired[e.row] != 0 || pm_->bound_row[e.row]) {
            auto it = std::lower_bound(pm_->fx_col.begin(), pm_->fx_col.end(), c + 1);
            if (it == pm_->fx_col.end() || *it != c + 1) throw std::runtime_error("a fixed column is not in the map");
            size_t q = static_cast<size_t>(it - pm_->fx_col.begin());
            fixed_.push_back(Entry{e.row, pm_->fx_root[q] - 1, x * pm_->fx_mult[q]});
          }
        }
        continue;
      }
      if (ired[e.row] == 0) continue;                 // an eliminated row
      if (jred[c] == 0) {                             // an eliminated column
        x *= coef[c];
        c = ref[c] - 1;
        if (c < 0 || jred[c] == 0) throw std::runtime_error("substitution refers to an eliminated column");
      }
      push(ired[e.row] - 1, jred[c] - 1, x);
    }
  }
  close();
  merge_ = true;
  tol_ = tol;
  if (!moved) {
    std::vector<double>().swap(shift_);
    std::vector<double>().swap(shift_mag_);
  }
}

int64_t Sink::settle_shift(const double* rhs, int64_t n, double rel) {
  if (shift_.empty() || static_cast<int64_t>(shift_.size()) != n) return 0;
  int64_t settled = 0;
  for (int64_t r = 0; r < n; ++r) {
    if (shift_mag_[r] == 0.0) continue;
    double v = rhs[r] + shift_[r];
    if (v != 0.0 && std::fabs(v) < rel * (std::fabs(rhs[r]) + shift_mag_[r])) {
      shift_[r] = -rhs[r];
      ++settled;
    }
  }
  return settled;
}

// Bucket boundaries cut at equal entry counts: a boundary moves on once the
// bucket holds its share, so a bucket holds at least one column.
void Sink::cut_bounds(const int64_t* col_nnz) {
  int64_t total = 0;
  for (int64_t c = 0; c < ncol_; ++c) total += col_nnz[c];
  int64_t share = total / buckets_ + 1;
  bounds_.assign(buckets_ + 1, ncol_);
  bounds_[0] = 0;
  int b = 1;
  int64_t acc = 0;
  for (int64_t c = 0; c < ncol_ && b < buckets_; ++c) {
    acc += col_nnz[c];
    if (acc >= share) { bounds_[b++] = c + 1; acc = 0; }
  }
}

Sink::~Sink() {
  for (FILE* f : files_) if (f) std::fclose(f);
}

std::string Sink::bucket_path(int b) const {
  return dir_ + "/b" + std::to_string(b) + ".bin";
}

void Sink::flush(int b) {
  if (buf_[b].empty()) return;
  size_t n = buf_[b].size();
  if (std::fwrite(buf_[b].data(), sizeof(Entry), n, files_[b]) != n) {
    throw std::runtime_error("write failed on " + bucket_path(b));
  }
  buf_[b].clear();
}

void Sink::push(int32_t r, int32_t c, double x) {
  if (r < 0 || r >= nrow_ || c < 0 || c >= ncol_) throw std::runtime_error("entry outside the LP dimensions");
  int b = bucket_of(c);
  buf_[b].push_back(Entry{r, c, x});
  counts_[r]++;
  nnz_++;
  if (buf_[b].size() >= cap_) flush(b);
}

void Sink::set_map(const int* ired, const int* jred, const int* ref, const double* coef,
                   int64_t nrow_full, int64_t ncol_full, double tol) {
  mapped_ = true;
  ired_ = ired; jred_ = jred; ref_ = ref; coef_ = coef;
  nrow_full_ = nrow_full; ncol_full_ = ncol_full; tol_ = tol;
}

void Sink::write(const int* i, const int* j, const double* x, int64_t n) {
  if (closed_) throw std::runtime_error("the sink is closed");
  if (!mapped_) {
    for (int64_t k = 0; k < n; ++k) push(i[k] - 1, j[k] - 1, x[k]);
    return;
  }
  // substitute, then sum what lands on the same (row, column) of one row
  std::vector<Entry> e;
  e.reserve(static_cast<size_t>(n));
  for (int64_t k = 0; k < n; ++k) {
    int32_t r = i[k], c = j[k];
    if (r < 1 || r > nrow_full_ || c < 1 || c > ncol_full_) throw std::runtime_error("entry outside the LP dimensions");
    if (ired_[r - 1] == 0) continue;                 // an eliminated row
    double v = x[k];
    if (jred_[c - 1] == 0) {                         // an eliminated column
      if (ref_[c - 1] == 0) continue;                // fixed at zero
      v *= coef_[c - 1];
      c = ref_[c - 1];
      if (c < 1 || jred_[c - 1] == 0) throw std::runtime_error("substitution refers to an eliminated column");
    }
    e.push_back(Entry{r, c, v});
  }
  std::sort(e.begin(), e.end(), [](const Entry& a, const Entry& b) {
    return a.row < b.row || (a.row == b.row && a.col < b.col);
  });
  size_t k = 0;
  while (k < e.size()) {
    size_t m = k + 1;
    double v = e[k].x;
    while (m < e.size() && e[m].row == e[k].row && e[m].col == e[k].col) { v += e[m].x; ++m; }
    if (std::fabs(v) > tol_) push(ired_[e[k].row - 1] - 1, jred_[e[k].col - 1] - 1, v);
    k = m;
  }
}

void Sink::close() {
  if (closed_) return;
  for (int b = 0; b < buckets_; ++b) {
    flush(b);
    std::fclose(files_[b]);
    files_[b] = nullptr;
  }
  closed_ = true;
}

namespace {

std::vector<Entry> read_entries(const std::string& path) {
  std::vector<Entry> v;
  FILE* f = std::fopen(path.c_str(), "rb");
  if (!f) throw std::runtime_error("cannot read bucket file " + path);
  v.resize(static_cast<size_t>(file_bytes(path) / sizeof(Entry)));
  if (!v.empty() && std::fread(v.data(), sizeof(Entry), v.size(), f) != v.size()) {
    std::fclose(f);
    throw std::runtime_error("short read on " + path);
  }
  std::fclose(f);
  return v;
}

}  // namespace

std::vector<Entry> Sink::read_bucket_raw(int b) const { return read_entries(bucket_path(b)); }

std::vector<Entry> Sink::read_bucket(int b) const { return read_file(bucket_path(b)); }

std::vector<Entry> Sink::read_file(const std::string& path) const {
  std::vector<Entry> v = read_entries(path);
  std::sort(v.begin(), v.end(), [](const Entry& a, const Entry& c) {
    return a.col < c.col || (a.col == c.col && a.row < c.row);
  });
  if (!merge_ || v.empty()) return v;
  // entries of one (row, column) summed; a sum within the tolerance dropped
  size_t w = 0;
  for (size_t k = 0; k < v.size();) {
    size_t m = k + 1;
    double x = v[k].x;
    while (m < v.size() && v[m].col == v[k].col && v[m].row == v[k].row) { x += v[m].x; ++m; }
    if (std::fabs(x) > tol_) { v[w] = v[k]; v[w].x = x; ++w; }
    k = m;
  }
  v.resize(w);
  return v;
}

namespace {

const int kSamples = 8;

// A column's entries in one block of rows, as pass 1 keeps it
struct Segment {
  int32_t col, block, len;
  uint64_t rows;              // hash of the row ids
  double s[kSamples];         // entries at spread positions, over the first
  int32_t group;              // -1: none
};

uint64_t mix(uint64_t h, uint64_t v) {
  h ^= v + 0x9e3779b97f4a7c15ULL + (h << 6) + (h >> 2);
  return h;
}

// The runs of one column's entries (ascending rows) by block, in block
// order: `idx` receives the entry positions, `cut` the run boundaries.
void block_runs(const std::vector<Entry>& v, size_t k0, size_t k1, const int32_t* block,
                std::vector<uint32_t>& idx, std::vector<uint32_t>& cut) {
  idx.resize(k1 - k0);
  for (size_t k = k0; k < k1; ++k) idx[k - k0] = static_cast<uint32_t>(k);
  std::stable_sort(idx.begin(), idx.end(), [&](uint32_t a, uint32_t b) { return block[v[a].row] < block[v[b].row]; });
  cut.clear();
  cut.push_back(0);
  for (size_t p = 1; p < idx.size(); ++p) {
    if (block[v[idx[p]].row] != block[v[idx[p - 1]].row]) cut.push_back(static_cast<uint32_t>(p));
  }
  cut.push_back(static_cast<uint32_t>(idx.size()));
}

}  // namespace

Sink::Aggregate Sink::aggregate(const int32_t* block, int min_len, double tol) {
  if (!closed_) throw std::runtime_error("close the sink before aggregating it");
  if (extra_ > 0) throw std::runtime_error("the sink is aggregated already");
  if (min_len < 2) min_len = 2;
  Aggregate out;
  const int64_t nrow0 = nrow_, ncol0 = ncol_;

  // pass 1: the segments long enough to compare, and the entry counts
  std::vector<Segment> segs;
  std::vector<int64_t> col_nnz(static_cast<size_t>(ncol0), 0);
  std::vector<uint32_t> idx, cut;
  for (int b = 0; b < buckets_; ++b) {
    std::vector<Entry> v = read_bucket(b);
    for (size_t k0 = 0; k0 < v.size();) {
      size_t k1 = k0;
      while (k1 < v.size() && v[k1].col == v[k0].col) ++k1;
      col_nnz[v[k0].col] = static_cast<int64_t>(k1 - k0);
      if (k1 - k0 >= static_cast<size_t>(min_len)) {
        block_runs(v, k0, k1, block, idx, cut);
        for (size_t r = 0; r + 1 < cut.size(); ++r) {
          uint32_t a = cut[r], z = cut[r + 1];
          int32_t blk = block[v[idx[a]].row];
          if (blk <= 0 || z - a < static_cast<uint32_t>(min_len)) continue;
          Segment s;
          s.col = v[k0].col; s.block = blk; s.len = static_cast<int32_t>(z - a); s.group = -1;
          uint64_t h = 1469598103934665603ULL;
          for (uint32_t p = a; p < z; ++p) h = mix(h, static_cast<uint64_t>(v[idx[p]].row));
          s.rows = h;
          double x0 = v[idx[a]].x;
          for (int q = 0; q < kSamples; ++q) {
            uint32_t p = a + static_cast<uint32_t>((static_cast<uint64_t>(q) * (z - a - 1)) / (kSamples - 1));
            s.s[q] = v[idx[p]].x / x0;
          }
          segs.push_back(s);
        }
      }
      k0 = k1;
    }
  }

  // candidate groups: the segments of one block over the same rows whose
  // sampled entries agree; the entries are compared one by one in pass 2
  std::sort(segs.begin(), segs.end(), [](const Segment& a, const Segment& b) {
    if (a.block != b.block) return a.block < b.block;
    if (a.len != b.len) return a.len < b.len;
    if (a.rows != b.rows) return a.rows < b.rows;
    return a.col < b.col;
  });
  int32_t ngroup = 0;
  for (size_t a = 0; a < segs.size();) {
    size_t z = a;
    while (z < segs.size() && segs[z].block == segs[a].block && segs[z].len == segs[a].len && segs[z].rows == segs[a].rows) ++z;
    std::vector<size_t> rep;          // the first segment of each cluster
    std::vector<int32_t> size;
    std::vector<int32_t> of(z - a, -1);
    for (size_t k = a; k < z; ++k) {
      for (size_t c = 0; c < rep.size(); ++c) {
        bool same = true;
        for (int q = 0; q < kSamples && same; ++q) {
          double u = segs[rep[c]].s[q], w = segs[k].s[q];
          same = std::fabs(u - w) <= 1e-9 * std::max(1.0, std::fabs(u));
        }
        if (same) { of[k - a] = static_cast<int32_t>(c); ++size[c]; break; }
      }
      if (of[k - a] < 0) { of[k - a] = static_cast<int32_t>(rep.size()); rep.push_back(k); size.push_back(1); }
    }
    std::vector<int32_t> gid(rep.size(), -1);
    for (size_t c = 0; c < rep.size(); ++c) {
      // worth it when the entries dropped outnumber the ones the row adds
      int64_t g = size[c], len = segs[a].len;
      if (g >= 2 && (g - 1) * len > g + 1) gid[c] = ngroup++;
    }
    for (size_t k = a; k < z; ++k) segs[k].group = gid[of[k - a]];
    a = z;
  }
  if (ngroup == 0) return out;
  segs.erase(std::remove_if(segs.begin(), segs.end(), [](const Segment& s) { return s.group < 0; }), segs.end());
  std::sort(segs.begin(), segs.end(), [](const Segment& a, const Segment& b) {
    return a.col < b.col || (a.col == b.col && a.block < b.block);
  });
  // the first member of a group in column order carries its entries to z
  std::vector<int32_t> first(static_cast<size_t>(ngroup), -1);
  for (const Segment& s : segs) if (first[s.group] < 0) first[s.group] = s.col;

  // the entry counts of the aggregated LP, for the bucket boundaries
  col_nnz.resize(static_cast<size_t>(ncol0 + ngroup), 0);
  for (const Segment& s : segs) {
    col_nnz[s.col] -= s.len - 1;
    if (first[s.group] == s.col) col_nnz[ncol0 + s.group] = s.len + 1;
  }

  // pass 2: the raw buckets move aside and the aggregated LP is spooled
  std::vector<std::string> raw(buckets_);
  for (int b = 0; b < buckets_; ++b) {
    raw[b] = bucket_path(b) + ".raw";
    std::remove(raw[b].c_str());
    if (std::rename(bucket_path(b).c_str(), raw[b].c_str()) != 0) throw std::runtime_error("cannot rename " + bucket_path(b));
  }
  int64_t before = nnz_;
  nrow_ = nrow0 + ngroup; ncol_ = ncol0 + ngroup;
  cut_bounds(col_nnz.data());
  std::vector<int64_t>().swap(col_nnz);
  counts_.assign(static_cast<size_t>(nrow_), 0);
  nnz_ = 0;
  closed_ = false;
  open_files();
  std::vector<std::vector<int32_t>> ref_row(static_cast<size_t>(ngroup));
  std::vector<std::vector<double>> ref_x(static_cast<size_t>(ngroup));
  std::vector<std::vector<int32_t>> mem_col(static_cast<size_t>(ngroup));
  std::vector<std::vector<double>> mem_f(static_cast<size_t>(ngroup));
  for (int b = 0; b < buckets_; ++b) {
    std::vector<Entry> v = read_file(raw[b]);
    std::remove(raw[b].c_str());
    for (size_t k0 = 0; k0 < v.size();) {
      size_t k1 = k0;
      while (k1 < v.size() && v[k1].col == v[k0].col) ++k1;
      int32_t c = v[k0].col;
      auto lo = std::lower_bound(segs.begin(), segs.end(), c, [](const Segment& s, int32_t col) { return s.col < col; });
      if (lo == segs.end() || lo->col != c) {
        for (size_t k = k0; k < k1; ++k) push(v[k].row, c, v[k].x);
        k0 = k1;
        continue;
      }
      block_runs(v, k0, k1, block, idx, cut);
      for (size_t r = 0; r + 1 < cut.size(); ++r) {
        uint32_t a = cut[r], z = cut[r + 1];
        int32_t blk = block[v[idx[a]].row];
        auto it = lo;
        while (it != segs.end() && it->col == c && it->block < blk) ++it;
        bool grouped = it != segs.end() && it->col == c && it->block == blk && it->len == static_cast<int32_t>(z - a);
        int32_t g = grouped ? it->group : -1;
        if (grouped && first[g] == c) {
          ref_row[g].resize(z - a); ref_x[g].resize(z - a);
          for (uint32_t p = a; p < z; ++p) {
            ref_row[g][p - a] = v[idx[p]].row; ref_x[g][p - a] = v[idx[p]].x;
            push(v[idx[p]].row, static_cast<int32_t>(ncol0 + g), v[idx[p]].x);
          }
          mem_col[g].push_back(c); mem_f[g].push_back(1.0);
          continue;
        }
        bool same = grouped && ref_row[g].size() == z - a;
        double f = same ? v[idx[a]].x / ref_x[g][0] : 0.0;
        for (uint32_t p = a; p < z && same; ++p) {
          double x = v[idx[p]].x;
          same = v[idx[p]].row == ref_row[g][p - a] && std::fabs(x - f * ref_x[g][p - a]) <= tol * std::fabs(x);
        }
        if (same) {
          mem_col[g].push_back(c); mem_f[g].push_back(f);
        } else {
          for (uint32_t p = a; p < z; ++p) push(v[idx[p]].row, c, v[idx[p]].x);
        }
      }
      k0 = k1;
    }
  }
  // the rows that define the new columns: z - sum of factor * member = 0
  for (int32_t g = 0; g < ngroup; ++g) {
    push(static_cast<int32_t>(nrow0 + g), static_cast<int32_t>(ncol0 + g), 1.0);
    for (size_t k = 0; k < mem_col[g].size(); ++k) {
      push(static_cast<int32_t>(nrow0 + g), mem_col[g][k], -mem_f[g][k]);
      out.group.push_back(g); out.col.push_back(mem_col[g][k]); out.factor.push_back(mem_f[g][k]);
    }
  }
  close();
  extra_ = ngroup;
  out.groups = ngroup;
  out.removed = before - nnz_;
  return out;
}

void Sink::remap(const PresolveMap& map, double tol) {
  int64_t nr = 0, nc = 0;
  for (int32_t v : map.ired) if (v > 0) ++nr;
  std::vector<int64_t> nnz;
  nnz.reserve(map.jred.size());
  for (size_t c = 0; c < map.jred.size(); ++c) if (map.jred[c] > 0) { ++nc; nnz.push_back(map.nnz[c]); }
  pm_ = &map;
  try {
    remap(map.ired.data(), map.jred.data(), map.ref.data(), map.coef.data(), nr, nc, tol, nnz.data());
  } catch (...) {
    pm_ = nullptr;
    throw;
  }
  pm_ = nullptr;
}

int64_t write_mps(const std::string& file, const Sink& sink, const LpInput& lp, const std::string& name) {
  if (!sink.closed()) throw std::runtime_error("close the sink before writing the MPS");
  const PresolveMap* map = lp.map;
  // the LP's own rows and columns; the appended ones follow
  const int64_t extra = sink.extra();
  int64_t nrow = sink.nrow() - extra, ncol = sink.ncol() - extra;
  if (map) {
    if (static_cast<int64_t>(map->ired.size()) != lp.nrow_full || static_cast<int64_t>(map->jred.size()) != lp.ncol_full)
      throw std::runtime_error("the map does not match the LP dimensions");
  } else if (nrow != lp.nrow_full || ncol != lp.ncol_full) {
    throw std::runtime_error("the LP dimensions do not match the sink's");
  }
  auto small = [&](double v) { return std::fabs(v) < lp.tol ? 0.0 : v; };
  // the full column behind each reduced column, and the reduced objective
  // (an eliminated column's entry moves to its reference, scaled)
  std::vector<int32_t> full_of(static_cast<size_t>(ncol));
  if (map) {
    for (int64_t c = 0; c < lp.ncol_full; ++c) if (map->jred[c] > 0) full_of[map->jred[c] - 1] = static_cast<int32_t>(c);
  } else {
    for (int64_t c = 0; c < ncol; ++c) full_of[c] = static_cast<int32_t>(c);
  }
  std::vector<double> obj(static_cast<size_t>(ncol), 0.0);
  for (int64_t k = 0; k < lp.obj_n; ++k) {
    int64_t c = lp.obj_j[k] - 1;
    double v = lp.obj_x[k];
    if (c < 0 || c >= lp.ncol_full) throw std::runtime_error("objective column outside the LP");
    if (map && map->jred[c] == 0) {
      if (map->ref[c] == 0) continue;                 // a fixed column: its cost is a constant
      v *= map->coef[c]; c = map->ref[c] - 1;
    }
    int64_t cr = map ? map->jred[c] - 1 : c;
    if (cr < 0) throw std::runtime_error("objective refers to an eliminated column");
    obj[cr] += v;
  }

  FILE* out = std::fopen(file.c_str(), "wb");
  if (!out) throw std::runtime_error("cannot open " + file + " for writing");
  std::string s;
  s.reserve(1 << 24);
  auto emit = [&]() {
    if (s.size() < (1u << 23)) return;
    std::fwrite(s.data(), 1, s.size(), out);
    s.clear();
  };

  s += "NAME        " + name + "\n";
  if (lp.maximum) s += "OBJSENSE\n    MAX\n";

  // rows: the type from the sense; a ranged row carries its width in RANGES
  s += "ROWS\n N  Obj\n";
  std::vector<char> rtype(static_cast<size_t>(nrow));
  {
    int64_t r = 0;
    for (int64_t rf = 0; rf < lp.nrow_full; ++rf) {
      if (map && map->ired[rf] == 0) continue;
      char t;
      switch (lp.sense[rf]) {
        case 0: t = 'E'; break;
        case 1: t = 'L'; break;
        case 2: t = 'G'; break;
        default: throw std::runtime_error("row " + std::to_string(rf + 1) + " has an unknown sense");
      }
      rtype[r] = t;
      s += ' '; s += t; s += "  r"; s += std::to_string(r); s += '\n';
      ++r;
      emit();
    }
    for (int64_t g = 0; g < extra; ++g) { s += " E  r"; s += std::to_string(nrow + g); s += '\n'; emit(); }
  }

  // columns: objective entry, then the matrix entries in row order; a column
  // without any entry is kept with an explicit zero objective
  s += "COLUMNS\n";
  int64_t written = 0;
  for (int b = 0; b < sink.buckets(); ++b) {
    std::vector<Entry> e = sink.read_bucket(b);
    int64_t c0 = sink.bucket_begin(b);
    int64_t c1 = sink.bucket_end(b);
    size_t k = 0;
    for (int64_t c = c0; c < c1; ++c) {
      std::string cname = "c" + std::to_string(c);
      bool any = false;
      if (c < ncol && obj[c] != 0.0) {
        s += "    "; s += cname; s += "  Obj  "; fmt_num(obj[c], s); s += '\n';
        any = true;
      }
      while (k < e.size() && e[k].col == c) {
        s += "    "; s += cname; s += "  r"; s += std::to_string(e[k].row); s += "  ";
        fmt_num(e[k].x, s); s += '\n';
        ++k; ++written; any = true;
        emit();
      }
      if (!any) { s += "    "; s += cname; s += "  Obj  0\n"; }
      emit();
    }
    if (k != e.size()) throw std::runtime_error("bucket " + std::to_string(b) + " holds entries outside its column range");
  }

  const std::vector<double>& shift = sink.row_shift();
  s += "RHS\n";
  {
    int64_t r = 0;
    for (int64_t rf = 0; rf < lp.nrow_full; ++rf) {
      if (map && map->ired[rf] == 0) continue;
      double v = small(shift.empty() ? lp.rhs[rf] : lp.rhs[rf] + shift[rf]);
      if (v != 0.0) { s += "    RHS  r"; s += std::to_string(r); s += "  "; fmt_num(v, s); s += '\n'; emit(); }
      ++r;
    }
  }
  // no ranged rows: every row is an equality or one-sided

  // bounds: the MPS default is [0, +inf); everything else is stated
  s += "BOUNDS\n";
  for (int64_t c = 0; c < ncol; ++c) {
    int64_t cf = full_of[c];
    double lo = map ? map->col_lo[cf] : lp.col_lo[cf];
    double up = map ? map->col_up[cf] : lp.col_up[cf];
    if (std::isfinite(lo)) lo = small(lo);
    if (std::isfinite(up)) up = small(up);
    std::string cn = "c" + std::to_string(c);
    if (lo == 0.0 && is_inf(up) && up > 0) continue;
    if (is_inf(lo) && is_inf(up)) { s += " FR BND  " + cn + "\n"; emit(); continue; }
    // bounds equal within the tolerance are one fixed value; a wider crossing
    // is an infeasible LP, stopped here rather than handed to a solver
    if (!is_inf(lo) && !is_inf(up) && lo != up) {
      double gap = std::fabs(lo - up), scale = std::max({1.0, std::fabs(lo), std::fabs(up)});
      if (gap <= 1e-9 * scale) { lo = up = 0.5 * (lo + up); }
      else if (lo > up) {
        throw std::runtime_error("column " + cn + " has crossing bounds (lower " + std::to_string(lo) +
                                 " > upper " + std::to_string(up) + "): the LP is infeasible");
      }
    }
    if (lo == up) { s += " FX BND  " + cn + "  "; fmt_num(lo, s); s += '\n'; emit(); continue; }
    if (is_inf(lo)) {
      s += " MI BND  " + cn + "\n";
      s += " UP BND  " + cn + "  "; fmt_num(up, s); s += '\n';
      emit(); continue;
    }
    // a finite lower bound is stated whenever it is not the default, and
    // before a negative upper bound, which some readers would otherwise read
    // as implying a lower bound of -infinity
    if (lo != 0.0 || up < 0.0) { s += " LO BND  " + cn + "  "; fmt_num(lo, s); s += '\n'; }
    if (!is_inf(up)) { s += " UP BND  " + cn + "  "; fmt_num(up, s); s += '\n'; }
    emit();
  }
  for (int64_t g = 0; g < extra; ++g) { s += " FR BND  c" + std::to_string(ncol + g) + "\n"; emit(); }
  s += "ENDATA\n";
  std::fwrite(s.data(), 1, s.size(), out);
  std::fclose(out);
  return written;
}

}  // namespace multimod
