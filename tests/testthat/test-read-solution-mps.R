# =============================================================================
# Reading a solved MPS back into a model
# =============================================================================
#
# The return leg of the cloud workflow. write_mps() emits positional names
# (c0, r0, ...), so a solution file is only interpretable together with the
# col_index / row_index tables written beside it.
#
# The round-trip tests fabricate a HiGHS-format solution file from solve_highs()'s
# own answer rather than shelling out to a solver, so they need no external
# toolchain. The format itself was verified against highspy 1.15.1
# (Highs.writeSolution(path, 0)).
# =============================================================================

EXPECTED_OBJECTIVE <- 46398.4234209742

# Write a HiGHS raw-format solution file from known values.
fake_sol <- function(path, col_primal, col_dual, row_primal, row_dual,
                     objective, status = "Optimal") {
  nc <- length(col_primal)
  nr <- length(row_primal)
  writeLines(c(
    "Model status", status, "",
    "# Primal solution values", "Feasible",
    paste("Objective", format(objective, digits = 17)),
    paste("# Columns", nc), paste0("c", seq_len(nc) - 1L, " ", col_primal),
    paste("# Rows", nr), paste0("r", seq_len(nr) - 1L, " ", row_primal), "",
    "# Dual solution values", "Feasible",
    paste("# Columns", nc), paste0("c", seq_len(nc) - 1L, " ", col_dual),
    paste("# Rows", nr), paste0("r", seq_len(nr) - 1L, " ", row_dual)
  ), path)
  path
}

test_that("read_highs_solution parses the raw format", {
  f <- withr::local_tempfile(fileext = ".sol")
  fake_sol(f, c(1.5, 0), c(0, 2), c(10, 1), c(0.25, 0), objective = 1.5)

  s <- read_highs_solution(f)

  expect_equal(s$status, "Optimal")
  expect_equal(s$objective, 1.5)
  expect_equal(s$columns$name, c("c0", "c1"))
  expect_equal(s$columns$primal, c(1.5, 0))
  expect_equal(s$columns$dual, c(0, 2))
  expect_equal(s$rows$primal, c(10, 1))
  expect_equal(s$rows$dual, c(0.25, 0))
})

test_that("a non-optimal status is refused unless asked for", {
  f <- withr::local_tempfile(fileext = ".sol")
  fake_sol(f, 1, 0, 1, 0, objective = 1, status = "Infeasible")

  expect_error(read_highs_solution(f), "not optimal")
  expect_equal(read_highs_solution(f, require_optimal = FALSE)$status, "Infeasible")
})

test_that("a truncated solution file errors rather than reading partially", {
  f <- withr::local_tempfile(fileext = ".sol")
  fake_sol(f, c(1, 2, 3), c(0, 0, 0), c(1, 2), c(0, 0), objective = 1)
  ln <- readLines(f)
  # drop the last two column entries but leave the declared count at 3
  writeLines(ln[-c(9, 10)], f)

  # either the count check or the primal/dual length check must catch it
  expect_error(read_highs_solution(f))
})

test_that("a solution for a different model is rejected", {
  skip_on_cran() # full energyRt model: run locally and in CI
  skip_if_not_installed("highs")
  data(example_models, package = "multimod")
  m <- example_models$energyRt$multimod
  lp <- model_to_lp(m)

  f <- withr::local_tempfile(fileext = ".sol")
  # deliberately one column short of the index
  n <- nrow(lp$col_index) - 1L
  fake_sol(f, rep(0, n), rep(0, n),
    rep(0, nrow(lp$row_index)), rep(0, nrow(lp$row_index)),
    objective = 0
  )

  expect_error(
    read_mps_solution(f, col_index = lp$col_index, row_index = lp$row_index),
    "must describe the same model"
  )
})

test_that("read_mps_solution reproduces the in-process solve exactly", {
  skip_on_cran() # full energyRt model: run locally and in CI
  skip_if_not_installed("highs")
  data(example_models, package = "multimod")
  m <- example_models$energyRt$multimod

  lp <- model_to_lp(m)
  ref <- solve_highs(m, lp = lp, attach = FALSE)

  f <- withr::local_tempfile(fileext = ".sol")
  fake_sol(f, ref$primal$value, ref$primal$reduced_cost,
    ref$dual$value, ref$dual$marginal,
    objective = ref$objective
  )

  s <- read_mps_solution(f, col_index = lp$col_index, row_index = lp$row_index)

  expect_equal(s$objective, EXPECTED_OBJECTIVE, tolerance = 1e-8)
  expect_equal(s$primal$j, ref$primal$j)
  expect_equal(s$primal$value, ref$primal$value, tolerance = 1e-9)
  expect_equal(s$dual$marginal, ref$dual$marginal, tolerance = 1e-9)
  # marginals are the reason for carrying the dual section at all
  expect_true(any(s$dual$marginal != 0))
})

test_that("index tables round-trip through write_mps and are found again", {
  skip_on_cran() # full energyRt model: run locally and in CI
  skip_if_not_installed("highs")
  data(example_models, package = "multimod")
  m <- example_models$energyRt$multimod

  d <- withr::local_tempdir()
  lp <- model_to_lp(m)
  write_mps(m, file.path(d, "model.mps"), lp = lp)

  # the dim-name sidecar keeps the bundle self-describing even for csv, which
  # does not preserve R attributes
  expect_true(file.exists(file.path(d, "model_dim_names.csv")))

  idx <- multimod:::.load_mps_index(d, NULL, "parquet")
  expect_equal(nrow(idx$col_index), nrow(lp$col_index))
  expect_equal(nrow(idx$row_index), nrow(lp$row_index))
  expect_equal(
    attr(idx$col_index, "dim_names")$vTechAct,
    c("tech", "region", "year", "timeslice")
  )
})

test_that("write_energyrt_output writes one file per variable, nonzeros only", {
  skip_on_cran() # full energyRt model: run locally and in CI
  skip_if_not_installed("highs")
  data(example_models, package = "multimod")
  m <- example_models$energyRt$multimod

  lp <- model_to_lp(m)
  r <- solve_highs(m, lp = lp, attach = FALSE)
  d <- withr::local_tempdir()
  written <- write_energyrt_output(r, d, format = "arrow")

  vl <- readLines(file.path(d, "variable_list.csv"))
  expect_equal(vl[1], "value") # energyRt's header
  expect_true(length(vl) > 1)
  # One .arrow per listed variable, plus the three files energyRt's
  # read_solution() requires. Asserted by name rather than by a bare count:
  # the count silently drifts whenever the contract gains a file, which is
  # exactly what happened when raw_data_set.csv and log.csv were added.
  n_vars <- length(vl) - 1L # minus the "value" header
  expect_equal(sum(grepl("[.]arrow$", written)), n_vars)
  expect_setequal(
    basename(written[!grepl("[.]arrow$", written)]),
    c("variable_list.csv", "raw_data_set.csv", "log.csv")
  )

  # each file carries that variable's own dimension names, not i1..iN
  act <- arrow::read_ipc_file(file.path(d, "vTechAct.arrow"))
  expect_equal(names(act), c("tech", "region", "year", "timeslice", "value"))
  expect_type(act$year, "integer") # energyRt stores year as int
  expect_true(all(act$value != 0)) # nonzeros only

  # every variable's block must be its own rows - a name collision with the
  # `symbol` column previously gave every file the full nonzero set
  expect_true(nrow(act) < sum(r$primal$value != 0))
  expect_true(all(act$tech %in% unlist(m$sets$tech$data)))
})

# -----------------------------------------------------------------------------
# A verdict with no values
# -----------------------------------------------------------------------------
# An infeasible or unbounded model gets a `Model status` line and no primal
# section. `require_optimal = FALSE` asks for the file to be read anyway, so the
# status comes back with empty tables; it used to stop in .hi_sol_join() with
# "Solution file has no primal column values", which reads as a truncated file.

test_that("a solution file with no primal section reads as a status", {
  p <- tempfile(fileext = ".sol")
  writeLines(c("Model status", "Infeasible", ""), p)

  s <- read_highs_solution(p, require_optimal = FALSE)
  expect_identical(s$status, "Infeasible")
  expect_equal(nrow(s$columns), 0L)
  expect_equal(nrow(s$rows), 0L)
  expect_identical(colnames(s$columns), c("name", "primal", "dual"))

  # `require_optimal = TRUE` still refuses, on the status
  expect_error(read_highs_solution(p, require_optimal = TRUE), "not optimal")
})

test_that("a truncated optimal file is still an error", {
  # optimal status, but the values are missing: that IS a broken file
  p <- tempfile(fileext = ".sol")
  writeLines(c("Model status", "Optimal", ""), p)
  expect_error(read_highs_solution(p, require_optimal = TRUE),
               "no primal column values")
})

# -----------------------------------------------------------------------------
# cuOpt: duals and reduced costs beside the solution
# -----------------------------------------------------------------------------

test_that("a cuOpt solution picks up its .dual and .rc files", {
  d <- tempfile("cuopt-")
  dir.create(d)
  sol <- file.path(d, "model.sol")
  writeLines(c("# Status: Optimal", "# Objective value: 3", "c0 1", "c1 0"), sol)

  s <- read_cuopt_solution(sol)
  expect_null(s$rows)
  expect_true(all(is.na(s$columns$dual)))

  writeLines(c("# Status: Optimal", "r0 -5", "r1 0", "r2 2.5"),
             file.path(d, "model.dual"))
  writeLines(c("# Status: Optimal", "c0 0", "c1 4"), file.path(d, "model.rc"))
  s <- read_cuopt_solution(sol)
  expect_identical(s$rows$name, c("r0", "r1", "r2"))
  expect_equal(s$rows$dual, c(-5, 0, 2.5))
  expect_true(all(is.na(s$rows$primal)))
  expect_equal(s$columns$dual, c(0, 4))

  # files of another solve are not read with this solution
  writeLines(c("# Status: TimeLimit", "r0 1", "r1 1", "r2 1"),
             file.path(d, "model.dual"))
  expect_null(read_cuopt_solution(sol)$rows)

  # reduced costs must list the solution's columns
  writeLines(c("# Status: Optimal", "c0 0", "c7 4"), file.path(d, "model.rc"))
  expect_error(read_cuopt_solution(sol), "do not list the columns")
})

# -----------------------------------------------------------------------------
# Rows written as bounds: the dual is the reduced cost left on the column
# -----------------------------------------------------------------------------

test_that("a row written as a bound takes its dual from the column", {
  ci <- data.frame(j = 1:4)
  # rows: 2 * x1 <= 60 (active at x1 = 30), x2 <= 50 (slack), x3 >= 0 (active),
  # x4 <= 10 through an eliminated column (x4 = 0.5 * x1 is not used here),
  # and a second upper bound on x1 that is also active
  ri <- data.frame(
    bcol = c(1L, 2L, 3L, 1L), bcoef = c(2, 1, 1, 1),
    rhs = c(60, 50, 0, 30), sense = c("<=", "<=", ">=", "<=")
  )
  x <- c(30, 20, 0, NA)
  rc <- c(-4, 0, 5, NA)
  r <- multimod:::.bound_row_duals(ri, 1:4, ci, NULL, x, rc)
  expect_equal(r$dual, c(-2, 0, 5, 0))
  expect_setequal(r$cleared, c(1L, 3L))

  # the wrong side keeps the reduced cost on the column
  r <- multimod:::.bound_row_duals(ri[1, ], 1L, ci, NULL, x, c(4, 0, 0, NA))
  expect_equal(r$dual, 0)
  expect_length(r$cleared, 0)

  # an eliminated column is followed to the one it was written in terms of
  elim <- data.frame(col = 4L, ref = 1L, coef = 0.5, pass = 1L)
  ri2 <- data.frame(bcol = 4L, bcoef = 1, rhs = 15, sense = "<=")
  r <- multimod:::.bound_row_duals(ri2, 1L, ci, elim, x, rc)
  expect_equal(r$dual, -8)
  expect_identical(r$cleared, 1L)

  # a column with no reduced cost gives none
  elim0 <- data.frame(col = 4L, ref = NA_integer_, coef = NA_real_, pass = 1L)
  expect_true(is.na(multimod:::.bound_row_duals(ri2, 1L, ci, elim0, x, rc)$dual))
})
