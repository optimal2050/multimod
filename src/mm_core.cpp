// R binding of the native core: a block plan executed over R vectors.
//
// Tables arrive as a named list of named lists of columns; integer columns are
// join keys or column ids, double columns are values. The vectors are read in
// place, never copied. The plan arrives as nested lists mirroring
// multimod::Plan (see R/mx_plan.R for the lowering that writes them).
#include <cpp11.hpp>
#include <cpp11/doubles.hpp>
#include <cpp11/external_pointer.hpp>
#include <cpp11/integers.hpp>
#include <cpp11/list.hpp>
#include <cpp11/strings.hpp>

#include <algorithm>
#include <cstddef>
#include <cstring>
#include <functional>
#include <map>
#include <memory>
#include <string>
#include <utility>
#include <vector>

#include "multimod/block.h"
#include "multimod/mps.h"
#include "multimod/presolve.h"
#include "multimod/propagate.h"
#include "multimod/scan.h"

using namespace cpp11;

namespace {

multimod::OnPairs pairs_of(sexp x) {
  multimod::OnPairs out;
  if (x == R_NilValue) return out;
  strings v(x);
  if (v.size() == 0) return out;
  strings nm(v.names());
  for (R_xlen_t i = 0; i < v.size(); ++i) out.emplace_back(std::string(nm[i]), std::string(v[i]));
  return out;
}

std::string str_of(sexp x) {
  if (x == R_NilValue) return "";
  strings v(x);
  if (v.size() != 1) stop("a single string was expected, got %d", static_cast<int>(v.size()));
  return std::string(v[0]);
}

double num_of(sexp x, double dflt) {
  if (x == R_NilValue) return dflt;
  return doubles(x)[0];
}

std::vector<std::string> strs_of(sexp x) {
  std::vector<std::string> out;
  if (x == R_NilValue) return out;
  strings v(x);
  for (R_xlen_t i = 0; i < v.size(); ++i) out.emplace_back(v[i]);
  return out;
}

bool flag_of(sexp x) { return x != R_NilValue && Rf_asLogical(x) == TRUE; }

std::unique_ptr<multimod::Cond> cond_of(sexp x);
std::unique_ptr<multimod::NumExpr> num_expr_of(sexp x);

multimod::Step step_of(list st) {
  multimod::Step step;
  std::string op = str_of(st["op"]);
  if (op == "gate") step.op = multimod::StepOp::Gate;
  else if (op == "expand") step.op = multimod::StepOp::Expand;
  else if (op == "filter") step.op = multimod::StepOp::Filter;
  else if (op == "factor") step.op = multimod::StepOp::Factor;
  else if (op == "var") step.op = multimod::StepOp::Var;
  else stop("unknown plan step: %s", op.c_str());
  step.table = str_of(st["table"]);
  step.on = pairs_of(st["on"]);
  step.bind = pairs_of(st["bind"]);
  step.column = str_of(st["column"]);
  step.expr = num_expr_of(st["expr"]);
  step.cond = cond_of(st["cond"]);
  step.invert = flag_of(st["invert"]);
  return step;
}

std::vector<multimod::Step> steps_of(sexp x) {
  std::vector<multimod::Step> out;
  if (x == R_NilValue) return out;
  list steps(x);
  for (R_xlen_t s = 0; s < steps.size(); ++s) out.push_back(step_of(list(steps[s])));
  return out;
}

std::unique_ptr<multimod::NumExpr> num_expr_of(sexp x) {
  if (x == R_NilValue) return nullptr;
  list l(x);
  auto e = std::make_unique<multimod::NumExpr>();
  std::string kind = str_of(l["kind"]);
  if (kind == "const") {
    e->kind = multimod::NumExpr::Kind::Const;
    e->value = num_of(l["value"], 0.0);
  } else if (kind == "param") {
    e->kind = multimod::NumExpr::Kind::Param;
    e->table = str_of(l["table"]);
    e->on = pairs_of(l["on"]);
    e->column = str_of(l["column"]);
    e->value = num_of(l["default"], 0.0);
  } else if (kind == "bin") {
    e->kind = multimod::NumExpr::Kind::Binary;
    e->op = str_of(l["op"])[0];
    e->a = num_expr_of(l["a"]);
    e->b = num_expr_of(l["b"]);
  } else if (kind == "when") {
    e->kind = multimod::NumExpr::Kind::When;
    e->cond = cond_of(l["cond"]);
    e->a = num_expr_of(l["a"]);
    e->b = num_expr_of(l["b"]);
  } else if (kind == "agg") {
    e->kind = multimod::NumExpr::Kind::Agg;
    e->op = str_of(l["op"])[0];
    e->steps = steps_of(l["steps"]);
    e->a = num_expr_of(l["body"]);
  } else {
    stop("unknown numeric expression kind: %s", kind.c_str());
  }
  return e;
}

std::unique_ptr<multimod::Cond> cond_of(sexp x) {
  if (x == R_NilValue) return nullptr;
  list l(x);
  auto c = std::make_unique<multimod::Cond>();
  std::string kind = str_of(l["kind"]);
  if (kind == "and") { c->kind = multimod::Cond::Kind::And; c->a = cond_of(l["a"]); c->b = cond_of(l["b"]); }
  else if (kind == "or") { c->kind = multimod::Cond::Kind::Or; c->a = cond_of(l["a"]); c->b = cond_of(l["b"]); }
  else if (kind == "not") { c->kind = multimod::Cond::Kind::Not; c->a = cond_of(l["a"]); }
  else if (kind == "cmp") {
    c->kind = multimod::Cond::Kind::Cmp;
    c->op = str_of(l["op"]);
    c->x = num_expr_of(l["a"]);
    c->y = num_expr_of(l["b"]);
  } else if (kind == "member") {
    c->kind = multimod::Cond::Kind::Member;
    c->table = str_of(l["table"]);
    c->on = pairs_of(l["on"]);
  } else {
    stop("unknown condition kind: %s", kind.c_str());
  }
  return c;
}

multimod::Plan plan_of(list plan) {
  multimod::Plan p;
  p.rows = str_of(plan["rows"]);
  p.row_keys = strs_of(plan["row_keys"]);
  list terms(plan["terms"]);
  for (R_xlen_t t = 0; t < terms.size(); ++t) {
    list term(terms[t]);
    multimod::Term tm;
    tm.sign = num_of(term["sign"], 1.0);
    tm.steps = steps_of(term["steps"]);
    p.terms.push_back(std::move(tm));
  }
  return p;
}

multimod::Table table_of(list cols, const std::string& tname) {
  strings cnames(cols.names());
  multimod::Table tab;
  for (R_xlen_t c = 0; c < cols.size(); ++c) {
    sexp col = cols[c];
    std::string nm(cnames[c]);
    if (c > 0 && Rf_xlength(col) != tab.n) stop("table %s: column %s differs in length", tname.c_str(), nm.c_str());
    if (TYPEOF(col) == INTSXP) { tab.icols[nm] = INTEGER(col); tab.n = Rf_xlength(col); }
    else if (TYPEOF(col) == REALSXP) { tab.dcols[nm] = REAL(col); tab.n = Rf_xlength(col); }
    else stop("table %s: column %s is neither integer nor double", tname.c_str(), nm.c_str());
  }
  return tab;
}

sexp int_vector(const std::vector<int>& v) {
  sexp out = safe[Rf_allocVector](INTSXP, static_cast<R_xlen_t>(v.size()));
  if (!v.empty()) std::memcpy(INTEGER(out), v.data(), v.size() * sizeof(int));
  return out;
}

sexp dbl_vector(const std::vector<double>& v) {
  sexp out = safe[Rf_allocVector](REALSXP, static_cast<R_xlen_t>(v.size()));
  if (!v.empty()) std::memcpy(REAL(out), v.data(), v.size() * sizeof(double));
  return out;
}

list result_of(const multimod::Triplets& out) {
  sexp i = int_vector(out.i), j = int_vector(out.j), ri = int_vector(out.rhs_i);
  sexp coef = dbl_vector(out.coef), rhs = dbl_vector(out.rhs);
  writable::doubles st(out.stats.size());
  writable::strings stn(out.stats.size());
  for (size_t k = 0; k < out.stats.size(); ++k) { st[k] = out.stats[k].second; stn[k] = out.stats[k].first; }
  st.names() = stn;
  return writable::list({"i"_nm = i, "j"_nm = j, "coef"_nm = coef, "rhs_i"_nm = ri, "rhs"_nm = rhs,
                         "stats"_nm = st});
}

}  // namespace

// An executor over the tables of one lowered equation. The R vectors behind
// the tables are read in place; the external pointer's protected slot keeps
// them alive as long as the executor.
[[cpp11::register]]
sexp mm_block_open(list tables, int threads, double slice_rows) {
  std::map<std::string, multimod::Table> tbl;
  if (tables.size() > 0) {
    strings tnames(tables.names());
    for (R_xlen_t t = 0; t < tables.size(); ++t) {
      std::string nm(tnames[t]);
      tbl[nm] = table_of(list(tables[t]), nm);
    }
  }
  external_pointer<multimod::Executor> ptr(new multimod::Executor(std::move(tbl), threads, static_cast<int64_t>(slice_rows)));
  R_SetExternalPtrProtected(ptr, safe[Rf_cons](tables, R_NilValue));
  return sexp(static_cast<SEXP>(ptr));
}

// Register more tables on an open executor; names already present are kept.
// Returns the names that were added.
[[cpp11::register]]
strings mm_block_add(sexp ex, list tables) {
  external_pointer<multimod::Executor> p(ex);
  writable::strings added;
  if (tables.size() == 0) return added;
  strings tnames(tables.names());
  for (R_xlen_t t = 0; t < tables.size(); ++t) {
    std::string nm(tnames[t]);
    if (p->add_table(nm, table_of(list(tables[t]), nm))) added.push_back(nm);
  }
  R_SetExternalPtrProtected(ex, safe[Rf_cons](tables, R_ExternalPtrProtected(ex)));
  return added;
}

// Run a plan over one chunk of rows on an open executor.
// size of the executor's index cache, in bytes
[[cpp11::register]]
double mm_block_cache(sexp ex) {
  external_pointer<multimod::Executor> p(ex);
  return static_cast<double>(p->cache_bytes());
}

// drop least recently used indexes until the cache is within `bytes`
[[cpp11::register]]
void mm_block_trim(sexp ex, double bytes) {
  external_pointer<multimod::Executor> p(ex);
  p->trim_cache(bytes < 0 ? 0 : static_cast<size_t>(bytes));
}

[[cpp11::register]]
list mm_block_run(sexp ex, list plan, list rows) {
  external_pointer<multimod::Executor> p(ex);
  p->set_table("rows", table_of(rows, "rows"));
  multimod::Plan pl = plan_of(plan);
  multimod::Triplets out;
  try {
    out = p->run(pl);
  } catch (const std::exception& e) {
    stop("native block executor: %s", e.what());
  }
  return result_of(out);
}

// --- streaming sink -----------------------------------------------------------

[[cpp11::register]]
sexp mm_sink_open(std::string dir, int buckets, double nrow, double ncol) {
  external_pointer<multimod::Sink> ptr(new multimod::Sink(dir, buckets, static_cast<int64_t>(nrow),
                                                          static_cast<int64_t>(ncol)));
  return sexp(static_cast<SEXP>(ptr));
}

[[cpp11::register]]
void mm_sink_write(sexp sink, integers i, integers j, doubles x) {
  external_pointer<multimod::Sink> p(sink);
  if (i.size() != j.size() || i.size() != x.size()) stop("i, j and x differ in length");
  try {
    p->write(INTEGER(i), INTEGER(j), REAL(x), i.size());
  } catch (const std::exception& e) {
    stop("sink: %s", e.what());
  }
}

// Run a plan over one chunk of rows and write the entries to the sink; only
// the constants (right-hand side) come back.
[[cpp11::register]]
list mm_block_run_sink(sexp ex, list plan, list rows, sexp sink) {
  external_pointer<multimod::Executor> p(ex);
  external_pointer<multimod::Sink> sk(sink);
  p->set_table("rows", table_of(rows, "rows"));
  multimod::Plan pl = plan_of(plan);
  multimod::Triplets out;
  try {
    out = p->run(pl);
    sk->write(out.i.data(), out.j.data(), out.coef.data(), static_cast<int64_t>(out.i.size()));
  } catch (const std::exception& e) {
    stop("native block executor: %s", e.what());
  }
  multimod::Triplets small;
  small.rhs_i = std::move(out.rhs_i);
  small.rhs = std::move(out.rhs);
  small.stats = std::move(out.stats);
  return result_of(small);
}

// The substitution the sink applies while writing. The R vectors are read in
// place; the sink's protected slot keeps them alive.
[[cpp11::register]]
void mm_sink_map(sexp sink, integers ired, integers jred, integers ref, doubles coef, double tol) {
  external_pointer<multimod::Sink> p(sink);
  if (ref.size() != jred.size() || coef.size() != jred.size()) stop("ref and coef must match jred");
  p->set_map(INTEGER(ired), INTEGER(jred), INTEGER(ref), REAL(coef), ired.size(), jred.size(), tol);
  R_SetExternalPtrProtected(sink, writable::list({ired, jred, ref, coef}));
}

// --- scan pass of the presolve --------------------------------------------

std::vector<uint8_t> mask_of(sexp x) {
  std::vector<uint8_t> out;
  if (x == R_NilValue) return out;
  R_xlen_t n = Rf_xlength(x);
  out.resize(static_cast<size_t>(n));
  if (TYPEOF(x) == INTSXP) {
    // levels: 0, 1, 2 or 3
    const int* v = INTEGER(x);
    for (R_xlen_t k = 0; k < n; ++k) out[k] = (v[k] >= 1 && v[k] <= 3) ? static_cast<uint8_t>(v[k]) : 0;
    return out;
  }
  if (TYPEOF(x) != LGLSXP) stop("a logical or integer vector was expected");
  const int* l = LOGICAL(x);
  for (R_xlen_t k = 0; k < n; ++k) out[k] = (l[k] == TRUE) ? 1 : 0;
  return out;
}

// `candidate`: a logical over the rows, the rows whose entries are tracked
// (NULL: all); the others only count
[[cpp11::register]]
sexp mm_scan_open(double nrow, double ncol, int track, sexp candidate, int threads) {
  try {
    external_pointer<multimod::Scan> ptr(new multimod::Scan(static_cast<int64_t>(nrow), static_cast<int64_t>(ncol), track,
                                                            mask_of(candidate), threads));
    return sexp(static_cast<SEXP>(ptr));
  } catch (const std::exception& e) {
    stop("scan: %s", e.what());
  }
}

// the scan writes every entry through to the sink as well
[[cpp11::register]]
void mm_scan_attach(sexp scan, sexp sink) {
  external_pointer<multimod::Scan> p(scan);
  external_pointer<multimod::Sink> s(sink);
  p->attach(s.get());
}

// The doubleton substitution composed from the scan; the tracked entries are
// consumed. `candidate`: the rows that may be dropped; `is_int`: the columns
// that may not be eliminated (each a logical, or NULL). The map stays in the
// core (external pointer); the eliminated table comes back as vectors.
[[cpp11::register]]
list mm_presolve_map(sexp scan, sexp candidate, sexp is_int, doubles col_lo, doubles col_up, int max_pass,
                     double tol, int threads, bool verbose, sexp sense, sexp rhs) {
  external_pointer<multimod::Scan> p(scan);
  if (col_lo.size() != p->ncol() || col_up.size() != p->ncol()) stop("column bounds do not match the column count");
  // senses (0 ==, 1 <=, 2 >=) and right-hand sides: with both, single-entry
  // rows become bounds
  const int* sn = nullptr;
  const double* rh = nullptr;
  if (sense != R_NilValue && rhs != R_NilValue) {
    if (TYPEOF(sense) != INTSXP || TYPEOF(rhs) != REALSXP) stop("sense must be integer and rhs double");
    if (Rf_xlength(sense) != p->nrow() || Rf_xlength(rhs) != p->nrow()) stop("sense and rhs do not match the row count");
    sn = INTEGER(sense);
    rh = REAL(rhs);
  }
  std::unique_ptr<multimod::PresolveMap> m(new multimod::PresolveMap());
  std::function<void(const std::string&)> log;
  if (verbose) log = [](const std::string& s) { message(s.c_str()); };
  try {
    *m = multimod::presolve_map(*p, mask_of(candidate), mask_of(is_int), REAL(col_lo), REAL(col_up), max_pass, tol, threads, log, sn, rh);
  } catch (const cpp11::unwind_exception&) {
    throw;  // an R condition or interrupt raised by the log
  } catch (const std::exception& e) {
    stop("presolve: %s", e.what());
  }
  sexp col = int_vector(m->el_col), ref = int_vector(m->el_ref), coef = dbl_vector(m->el_coef), pass = int_vector(m->el_pass);
  sexp cst = dbl_vector(m->el_cst);
  std::vector<int32_t>().swap(m->el_col); std::vector<int32_t>().swap(m->el_ref);
  std::vector<double>().swap(m->el_coef); std::vector<int32_t>().swap(m->el_pass);
  std::vector<double>().swap(m->el_cst);
  sexp rb_row = int_vector(m->rb_row), rb_col = int_vector(m->rb_col), rb_coef = dbl_vector(m->rb_coef);
  std::vector<int32_t>().swap(m->rb_row); std::vector<int32_t>().swap(m->rb_col); std::vector<double>().swap(m->rb_coef);
  double crossing = static_cast<double>(m->crossing);
  int passes = m->passes;
  external_pointer<multimod::PresolveMap> ptr(m.release());
  return writable::list({
    "map"_nm = sexp(static_cast<SEXP>(ptr)),
    "col"_nm = col, "ref"_nm = ref, "coef"_nm = coef, "cst"_nm = cst, "pass"_nm = pass,
    "rb_row"_nm = rb_row, "rb_col"_nm = rb_col, "rb_coef"_nm = rb_coef,
    "crossing"_nm = as_sexp(crossing), "passes"_nm = as_sexp(passes)});
}

// the reduced position of every column ("col") or row ("row"), NA when
// eliminated: the index tables' jred / ired columns
[[cpp11::register]]
sexp mm_map_positions(sexp map, std::string what) {
  external_pointer<multimod::PresolveMap> m(map);
  const std::vector<int32_t>& v = what == "col" ? m->jred : m->ired;
  sexp out = safe[Rf_allocVector](INTSXP, static_cast<R_xlen_t>(v.size()));
  int* o = INTEGER(out);
  for (size_t k = 0; k < v.size(); ++k) o[k] = v[k] > 0 ? v[k] : NA_INTEGER;
  return out;
}

// the map's full vectors (diagnostics and tests)
[[cpp11::register]]
list mm_map_vectors(sexp map) {
  external_pointer<multimod::PresolveMap> m(map);
  std::vector<double> nnz(m->nnz.begin(), m->nnz.end());
  return writable::list({
    "jred"_nm = int_vector(m->jred), "ired"_nm = int_vector(m->ired),
    "ref"_nm = int_vector(m->ref), "coef"_nm = dbl_vector(m->coef),
    "col_lo"_nm = dbl_vector(m->col_lo), "col_up"_nm = dbl_vector(m->col_up),
    "nnz"_nm = dbl_vector(nnz)});
}

// How the given columns (1-based, full index) resolve: `value`, the fixed
// value of a column that resolves to one (0 otherwise), and for a nonzero
// one the fixed column it resolves to and the factor (`root` 0 otherwise)
[[cpp11::register]]
list mm_map_resolve(sexp map, integers j) {
  external_pointer<multimod::PresolveMap> m(map);
  R_xlen_t n = j.size();
  std::vector<double> value(static_cast<size_t>(n), 0.0), mult(static_cast<size_t>(n), 0.0);
  std::vector<int> root(static_cast<size_t>(n), 0);
  for (R_xlen_t k = 0; k < n; ++k) {
    int c = INTEGER(j)[k];
    if (c < 1 || static_cast<size_t>(c) > m->jred.size()) stop("column outside the map");
    if (m->jred[c - 1] != 0 || m->ref[c - 1] != 0) continue;
    value[k] = m->coef[c - 1];
    auto it = std::lower_bound(m->fx_col.begin(), m->fx_col.end(), c);
    if (it != m->fx_col.end() && *it == c) {
      size_t q = static_cast<size_t>(it - m->fx_col.begin());
      root[k] = m->fx_root[q];
      mult[k] = m->fx_mult[q];
    }
  }
  return writable::list({"value"_nm = dbl_vector(value), "root"_nm = int_vector(root), "mult"_nm = dbl_vector(mult)});
}

// Columns the rows fix, by bound propagation over the spooled entries of a
// closed, unmapped sink (multimod::propagate): the column bounds with the
// fixed columns' closed, and the counts.
[[cpp11::register]]
list mm_propagate(sexp sink, integers sense, doubles rhs, doubles lo, doubles up, sexp is_int,
                  int max_pass, double rel) {
  external_pointer<multimod::Sink> p(sink);
  R_xlen_t nrow = rhs.size(), ncol = lo.size();
  if (sense.size() != nrow || up.size() != ncol) stop("propagate: lengths do not match");
  std::vector<uint8_t> ints;
  if (is_int != R_NilValue) {
    if (Rf_xlength(is_int) != ncol) stop("propagate: is_int has the wrong length");
    ints.resize(static_cast<size_t>(ncol));
    for (R_xlen_t k = 0; k < ncol; ++k) ints[k] = LOGICAL(is_int)[k] == TRUE;
  }
  multimod::Propagation r = multimod::propagate(*p, nrow, ncol, INTEGER(sense), REAL(rhs), REAL(lo), REAL(up),
                                                ints.empty() ? nullptr : ints.data(), max_pass, rel);
  writable::logicals met(nrow);
  for (R_xlen_t k = 0; k < nrow; ++k) met[k] = r.met[static_cast<size_t>(k)] ? TRUE : FALSE;
  return writable::list({"lo"_nm = dbl_vector(r.col_lo), "up"_nm = dbl_vector(r.col_up), "met"_nm = met,
                         "fixed"_nm = writable::doubles({static_cast<double>(r.fixed)}),
                         "crossing"_nm = writable::doubles({static_cast<double>(r.crossing)}),
                         "passes"_nm = writable::integers({r.passes})});
}

// after mm_sink_remap(): the right-hand side shift of every row (NULL when
// nothing moved) and the entries of the columns fixed at a nonzero value.
// `rhs` (full index) and `rel`: a remainder that is rounding is settled to
// zero first (Sink::settle_shift); `settled` counts those rows.
[[cpp11::register]]
list mm_sink_fixed(sexp sink, doubles rhs, double rel) {
  external_pointer<multimod::Sink> p(sink);
  double settled = static_cast<double>(p->settle_shift(REAL(rhs), rhs.size(), rel));
  const std::vector<multimod::Entry>& e = p->fixed_entries();
  std::vector<int> row(e.size()), col(e.size());
  std::vector<double> x(e.size());
  for (size_t k = 0; k < e.size(); ++k) { row[k] = e[k].row + 1; col[k] = e[k].col + 1; x[k] = e[k].x; }
  sexp shift = R_NilValue;
  if (!p->row_shift().empty()) shift = dbl_vector(p->row_shift());
  return writable::list({"shift"_nm = shift, "row"_nm = int_vector(row), "col"_nm = int_vector(col), "x"_nm = dbl_vector(x), "settled"_nm = writable::doubles({settled})});
}

// Write proportional columns on their sum within each block of rows (see
// Sink::aggregate). `block`: a block id per row of the sink, 0 for a row that
// takes no part. Returns the members (group and column 1-based, factor), the
// number of groups and the entries saved.
[[cpp11::register]]
list mm_sink_aggregate(sexp sink, integers block, int min_len, double tol) {
  external_pointer<multimod::Sink> p(sink);
  if (block.size() != p->nrow()) stop("block does not match the sink's rows");
  multimod::Sink::Aggregate a;
  try {
    a = p->aggregate(INTEGER(block), min_len, tol);
  } catch (const std::exception& e) {
    stop("sink: %s", e.what());
  }
  std::vector<int> group(a.group.size()), col(a.col.size());
  for (size_t k = 0; k < group.size(); ++k) { group[k] = a.group[k] + 1; col[k] = a.col[k] + 1; }
  return writable::list({"group"_nm = int_vector(group), "col"_nm = int_vector(col), "factor"_nm = dbl_vector(a.factor),
                         "groups"_nm = as_sexp(static_cast<double>(a.groups)),
                         "removed"_nm = as_sexp(static_cast<double>(a.removed))});
}

// apply a composed map to the spooled entries
[[cpp11::register]]
void mm_sink_remap(sexp sink, sexp map, double tol) {
  external_pointer<multimod::Sink> p(sink);
  external_pointer<multimod::PresolveMap> m(map);
  if (static_cast<int64_t>(m->ired.size()) != p->nrow() || static_cast<int64_t>(m->jred.size()) != p->ncol())
    stop("the map does not match the sink's dimensions");
  try {
    p->remap(*m, tol);
  } catch (const std::exception& e) {
    stop("sink: %s", e.what());
  }
}

[[cpp11::register]]
list mm_scan_counts(sexp scan) {
  external_pointer<multimod::Scan> p(scan);
  return writable::list({
    "row_counts"_nm = int_vector(std::vector<int>(p->row_counts().begin(), p->row_counts().end())),
    "col_counts"_nm = int_vector(std::vector<int>(p->col_counts().begin(), p->col_counts().end()))});
}

[[cpp11::register]]
void mm_scan_add(sexp scan, integers i, integers j, doubles x) {
  external_pointer<multimod::Scan> p(scan);
  if (i.size() != j.size() || i.size() != x.size()) stop("i, j and x differ in length");
  try {
    p->add(INTEGER(i), INTEGER(j), REAL(x), i.size());
  } catch (const std::exception& e) {
    stop("scan: %s", e.what());
  }
}

[[cpp11::register]]
list mm_block_run_scan(sexp ex, list plan, list rows, sexp scan) {
  external_pointer<multimod::Executor> p(ex);
  external_pointer<multimod::Scan> sc(scan);
  p->set_table("rows", table_of(rows, "rows"));
  multimod::Plan pl = plan_of(plan);
  multimod::Triplets out;
  try {
    out = p->run(pl);
    sc->add(out.i.data(), out.j.data(), out.coef.data(), static_cast<int64_t>(out.i.size()));
  } catch (const std::exception& e) {
    stop("native block executor: %s", e.what());
  }
  multimod::Triplets small;
  small.rhs_i = std::move(out.rhs_i);
  small.rhs = std::move(out.rhs);
  small.stats = std::move(out.stats);
  return result_of(small);
}

[[cpp11::register]]
list mm_scan_close(sexp scan) {
  external_pointer<multimod::Scan> p(scan);
  return writable::list({
    "row_counts"_nm = int_vector(std::vector<int>(p->row_counts().begin(), p->row_counts().end())),
    "col_counts"_nm = int_vector(std::vector<int>(p->col_counts().begin(), p->col_counts().end())),
    "row"_nm = int_vector(p->s_row()),
    "col"_nm = int_vector(p->s_col()),
    "x"_nm = dbl_vector(p->s_x())});
}

[[cpp11::register]]
list mm_sink_close(sexp sink) {
  external_pointer<multimod::Sink> p(sink);
  try {
    p->close();
  } catch (const std::exception& e) {
    stop("sink: %s", e.what());
  }
  return writable::list({"nnz"_nm = as_sexp(static_cast<double>(p->nnz())),
                         "row_counts"_nm = int_vector(std::vector<int>(p->row_counts().begin(), p->row_counts().end()))});
}

// `sense`: 0 '==', 1 '<=', 2 '>=' per full row; `rhs` per full row; the
// objective sparse (1-based full columns); column bounds per full column;
// `map` an external pointer or NULL
[[cpp11::register]]
double mm_mps_write(std::string file, sexp sink, sexp map, integers sense, doubles rhs,
                    integers obj_j, doubles obj_x, doubles col_lo, doubles col_up,
                    bool maximum, double tol) {
  external_pointer<multimod::Sink> p(sink);
  if (rhs.size() != sense.size()) stop("sense and rhs differ in length");
  if (col_lo.size() != col_up.size()) stop("column bounds differ in length");
  if (obj_j.size() != obj_x.size()) stop("objective positions and values differ in length");
  std::vector<int8_t> sc(static_cast<size_t>(sense.size()));
  for (R_xlen_t k = 0; k < sense.size(); ++k) sc[k] = static_cast<int8_t>(INTEGER(sense)[k]);
  multimod::LpInput lp{sc.data(), REAL(rhs), REAL(col_lo), REAL(col_up),
                       INTEGER(obj_j), REAL(obj_x), static_cast<int64_t>(obj_j.size()),
                       maximum, tol, static_cast<int64_t>(sense.size()), static_cast<int64_t>(col_lo.size()), nullptr};
  if (map != R_NilValue) {
    external_pointer<multimod::PresolveMap> m(map);
    lp.map = m.get();
  }
  try {
    return static_cast<double>(multimod::write_mps(file, *p, lp));
  } catch (const std::exception& e) {
    stop("mps: %s", e.what());
  }
}

// One-shot form: open, run, discard.
[[cpp11::register]]
list mm_exec_block(list plan, list tables) {
  sexp ex = mm_block_open(tables, 1, 16000000);
  list rows(tables["rows"]);
  return mm_block_run(ex, plan, rows);
}
