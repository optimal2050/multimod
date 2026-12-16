# Bound propagation over the spooled entries (write_mps(singletons = TRUE)):
# columns that the rows leave one value are fixed, whatever the length of the
# row, and the reduction that follows drops them.
#
# columns: n1..n6 (build), cap, act, u, all >= 0
#   off:  n1 + ... + n6 <= 0             a forcing row, six entries
#   cap:  cap - n1 - ... - n6 = 0        seven entries: cap follows
#   lim:  act - 0.5 cap <= 0
#   dem:  act + u >= 3
# min sum(n) + 0.1 cap + act + 10 u
prop_lp <- function() {
  i <- c(rep(1L, 6), rep(2L, 7), 3L, 3L, 4L, 4L)
  j <- c(1:6, 7L, 1:6, 8L, 7L, 8L, 9L)
  x <- c(rep(1, 6), 1, rep(-1, 6), 1, -0.5, 1, 1)
  list(i = i, j = j, x = x, sense = c("<=", "==", "<=", ">="), rhs = c(0, 0, 0, 3),
       cost = c(rep(1, 6), 0.1, 1, 10), lo = rep(0, 9), up = rep(Inf, 9))
}

prop_run <- function(lp, rel = 1e-12, max_pass = 10L) {
  ns <- asNamespace("multimod")
  dir <- tempfile("mm_prop_"); dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  sink <- ns$mm_sink_open(file.path(dir, "parts"), 2L, length(lp$rhs), length(lp$lo))
  ns$mm_sink_write(sink, lp$i, lp$j, lp$x)
  ns$mm_sink_close(sink)
  ns$mm_propagate(sink, match(lp$sense, c("==", "<=", ">=")) - 1L, as.double(lp$rhs),
                  as.double(lp$lo), as.double(lp$up), NULL, as.integer(max_pass), rel)
}

test_that("a forcing row fixes its columns and the rows behind it follow", {
  lp <- prop_lp()
  p <- prop_run(lp)
  # the six builds, the capacity and the activity it limits
  expect_equal(p$fixed, 8)
  expect_equal(p$lo[1:8], rep(0, 8))
  expect_equal(p$up[1:8], rep(0, 8))
  # u keeps its interval
  expect_equal(c(p$lo[9], p$up[9]), c(0, Inf))
  expect_equal(p$crossing, 0)
  # the three rows whose columns are all fixed are met; the demand row is not
  expect_identical(p$met, c(TRUE, TRUE, TRUE, FALSE))
  # one pass per link of the chain, and one that finds nothing
  expect_equal(p$passes, 4L)
})

test_that("a small right-hand side that is data is not taken for zero", {
  lp <- prop_lp()
  lp$rhs[1] <- 1e-9
  p <- prop_run(lp)
  expect_equal(p$fixed, 0)
  expect_identical(p$up, lp$up)
})

test_that("a row whose other columns are fixed gives the last one its value", {
  # x1 in [2, 2];  x1 + x2 + x3 + x4 + x5 + x6 = 7 with x3..x6 in [1, 1]
  lp <- list(i = rep(1L, 6), j = 1:6, x = rep(1, 6), sense = "==", rhs = 7,
             lo = c(2, 0, 1, 1, 1, 1), up = c(2, Inf, 1, 1, 1, 1))
  p <- prop_run(lp)
  expect_equal(p$fixed, 1)
  expect_equal(c(p$lo[2], p$up[2]), c(1, 1))
  # a row that contradicts a bound is reported and nothing is fixed
  lp$up[2] <- 0.5
  q <- prop_run(lp)
  expect_equal(q$fixed, 0)
  expect_equal(q$crossing, 1)
  expect_false(any(q$met))
  # all columns fixed at values that miss the row: the row stays
  lp$lo[2] <- 0.5
  z <- prop_run(lp)
  expect_false(z$met)
})

test_that("an integer column is left alone", {
  lp <- prop_lp()
  ns <- asNamespace("multimod")
  dir <- tempfile("mm_prop_"); dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  sink <- ns$mm_sink_open(file.path(dir, "parts"), 2L, 4, 9)
  ns$mm_sink_write(sink, lp$i, lp$j, lp$x)
  ns$mm_sink_close(sink)
  int <- c(TRUE, rep(FALSE, 8))
  p <- ns$mm_propagate(sink, match(lp$sense, c("==", "<=", ">=")) - 1L, lp$rhs, lp$lo, lp$up, int, 10L, 1e-12)
  expect_equal(c(p$lo[1], p$up[1]), c(0, Inf))
  expect_equal(p$up[2:6], rep(0, 5))
})

test_that("the reduced LP has the optimum and the solution of the full one", {
  skip_if_not_installed("highs")
  lp <- prop_lp()
  ns <- asNamespace("multimod")
  solve_it <- function(propagate) {
    dir <- tempfile("mm_prop_"); dir.create(dir)
    on.exit(unlink(dir, recursive = TRUE))
    n <- length(lp$lo); m <- length(lp$rhs)
    ci <- data.table::data.table(j = seq_len(n), symbol = c(rep("n", 6), "cap", "act", "u"),
                                 lo = lp$lo, up = lp$up, vtype = "positive")
    ri <- data.table::data.table(i = seq_len(m), symbol = c("off", "cap", "lim", "dem"),
                                 sense = lp$sense, rhs = lp$rhs)
    sink <- ns$mm_sink_open(file.path(dir, "parts"), 2L, m, n)
    scan <- ns$mm_scan_open(m, n, 4L, ifelse(lp$sense == "==" & lp$rhs == 0, 1L, 2L), 1L)
    ns$mm_scan_attach(scan, sink)
    ns$mm_scan_add(scan, lp$i, lp$j, lp$x)
    ns$mm_sink_close(sink)
    lo <- lp$lo; up <- lp$up; met <- NULL
    if (propagate) {
      p <- ns$mm_propagate(sink, match(lp$sense, c("==", "<=", ">=")) - 1L, lp$rhs, lo, up, NULL, 10L, 1e-12)
      lo <- p$lo; up <- p$up; met <- p$met
    }
    pm <- ns$.mx_presolve_map(scan, lp$sense, lp$rhs, lo, up, singletons = TRUE, met = met)
    map <- pm$map
    ns$mm_sink_remap(sink, map, 1e-12)
    fx <- ns$mm_sink_fixed(sink, as.double(lp$rhs), 1e-12)
    if (!is.null(fx$shift)) ri$shift <- fx$shift
    fixed <- data.table::data.table(row = fx$row, col = fx$col, coef = fx$x)
    rs <- ns$mm_map_resolve(map, seq_len(n))
    offset <- sum(lp$cost * rs$value)
    k <- which(rs$root > 0L)
    fixed <- rbind(fixed, data.table::data.table(row = 0L, col = rs$root[k], coef = lp$cost[k] * rs$mult[k]))
    ci$jred <- ns$mm_map_positions(map, "col")
    ri$ired <- ns$mm_map_positions(map, "row")
    ri$bcol <- NA_integer_; ri$bcoef <- NA_real_
    ri$bcol[pm$rowbounds$row] <- pm$rowbounds$col
    ri$bcoef[pm$rowbounds$row] <- pm$rowbounds$coef
    ns$mm_mps_write(file.path(dir, "model.mps"), sink, map, match(lp$sense, c("==", "<=", ">=")) - 1L,
                    lp$rhs, seq_len(n), lp$cost, ci$lo, ci$up, FALSE, 1e-12)
    ns$.write_index_tables(ci, ri, pm$eliminated, dir, "model", "csv",
      objective = list(symbol = "obj", sense = "min", offset = offset, flattened = TRUE), fixed = fixed)
    solve_mps(file.path(dir, "model.mps"))
    s <- read_mps_solution(file.path(dir, "model.sol"), index_dir = dir, format = "csv", solver = "highs")
    list(s = s, kept = sum(!is.na(ci$jred)), rows = sum(!is.na(ri$ired)))
  }
  a <- solve_it(FALSE)
  b <- solve_it(TRUE)
  expect_lt(b$kept, a$kept)
  # nothing is left: with act fixed the demand row is a bound on u
  expect_equal(b$rows, 0L)
  expect_equal(b$s$objective, a$s$objective, tolerance = 1e-9)
  expect_equal(b$s$objective, 30, tolerance = 1e-9)
  expect_equal(b$s$primal$value, a$s$primal$value, tolerance = 1e-9)
  expect_equal(b$s$primal$value, c(rep(0, 8), 3), tolerance = 1e-9)
})
