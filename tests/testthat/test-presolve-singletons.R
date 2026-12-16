# =============================================================================
# Single-entry rows in the streamed presolve: a row left with one entry is a
# bound on its column, and a column the bounds fix at zero leaves the LP
# =============================================================================

# x1 = 0;  x1 - 2 x2 + x3 = 0;  x4 >= 1;  -x5 <= -2;  x2 + x4 + x5 <= 10
single_lp <- function() {
  list(
    i = c(1L, 2L, 2L, 2L, 3L, 4L, 5L, 5L, 5L),
    j = c(1L, 1L, 2L, 3L, 4L, 5L, 2L, 4L, 5L),
    x = c(1, 1, -2, 1, 1, -1, 1, 1, 1),
    sense = c("==", "==", ">=", "<=", "<="),
    rhs = c(0, 0, 1, -2, 10),
    lo = rep(0, 5), up = rep(Inf, 5)
  )
}

single_map <- function(singletons) {
  ns <- asNamespace("multimod")
  p <- single_lp()
  tracked <- if (singletons) ifelse(p$sense == "==", 1L, 2L) else p$sense == "=="
  scan <- ns$mm_scan_open(5, 5, 4L, tracked, 1L)
  ns$mm_scan_add(scan, p$i, p$j, p$x)
  ns$.mx_presolve_map(scan, p$sense, p$rhs, p$lo, p$up,
    full = TRUE, singletons = singletons
  )
}

test_that("without the switch single-entry rows are left alone", {
  m <- single_map(FALSE)
  expect_equal(nrow(m$eliminated), 0L)
  expect_equal(nrow(m$rowbounds), 0L)
  expect_identical(m$ired, 1:5)
  expect_identical(m$jred, 1:5)
})

test_that("single-entry rows become bounds and a column fixed at zero is dropped", {
  m <- single_map(TRUE)
  # rows 1, 3 and 4 are bounds; row 2 is a doubleton once x1 is gone
  expect_setequal(m$rowbounds$row, c(1L, 3L, 4L))
  expect_equal(m$rowbounds$col[order(m$rowbounds$row)], c(1L, 4L, 5L))
  expect_equal(m$rowbounds$coef[order(m$rowbounds$row)], c(1, 1, -1))
  expect_identical(m$ired, c(0L, 0L, 0L, 0L, 1L))
  # x1 is fixed at zero, without a reference
  fx <- m$eliminated[m$eliminated$col == 1L]
  expect_equal(nrow(fx), 1L)
  expect_true(is.na(fx$ref))
  expect_equal(fx$coef, 0)
  expect_identical(m$jred[1], 0L)
  expect_identical(m$ref[1], 0L)
  # one of x2, x3 is expressed through the other: x3 = 2 x2
  dbl <- m$eliminated[m$eliminated$col != 1L]
  expect_equal(nrow(dbl), 1L)
  expect_true(all(c(dbl$col, dbl$ref) %in% 2:3))
  expect_equal(dbl$coef, if (dbl$col == 3L) 2 else 0.5)
  expect_gt(dbl$pass, fx$pass)
  # the bounds the rows stated
  expect_equal(m$col_lo[4:5], c(1, 2))
  expect_equal(m$col_up[4:5], c(Inf, Inf))
  # the full solution from the kept columns
  kept <- which(m$jred > 0L)
  val <- c(3, 1, 2)[seq_along(kept)]
  full <- multimod:::.expand_eliminated(
    val, ifelse(m$jred > 0L, m$jred, NA_integer_), m$eliminated
  )
  expect_equal(full[1], 0)
  expect_equal(full[1] - 2 * full[2] + full[3], 0)
})

test_that("an inequality left with one entry by a column fixed at zero becomes a bound", {
  ns <- asNamespace("multimod")
  # x1 = 0;  x2 - 3 x1 <= 0;  x2 + x3 + x4 <= 5;  x3 - x1 >= 1
  sense <- c("==", "<=", "<=", ">=")
  scan <- ns$mm_scan_open(4, 4, 4L, ifelse(sense == "==", 1L, 2L), 1L)
  ns$mm_scan_add(
    scan, c(1L, 2L, 2L, 3L, 3L, 3L, 4L, 4L), c(1L, 1L, 2L, 2L, 3L, 4L, 1L, 3L),
    c(1, -3, 1, 1, 1, 1, -1, 1)
  )
  m <- ns$.mx_presolve_map(scan, sense, c(0, 0, 5, 1), rep(0, 4), rep(Inf, 4),
    full = TRUE, singletons = TRUE
  )
  # row 2 is x2 <= 0 once x1 is gone, which fixes x2; row 4 is x3 >= 1
  expect_setequal(m$rowbounds$row, c(1L, 2L, 4L))
  expect_equal(m$rowbounds$col[order(m$rowbounds$row)], c(1L, 2L, 3L))
  expect_setequal(m$eliminated$col, 1:2)
  expect_true(all(is.na(m$eliminated$ref)))
  expect_equal(m$col_lo[3], 1)
  # row 3 keeps its two live entries
  expect_identical(m$ired, c(0L, 0L, 1L, 0L))
  expect_identical(m$jred, c(0L, 0L, 1L, 2L))
})

test_that("a second bound on a column fixed at zero that it cannot meet is reported", {
  ns <- asNamespace("multimod")
  # x1 = 0 and x1 >= 1
  scan <- ns$mm_scan_open(2, 1, 4L, c(1L, 2L), 1L)
  ns$mm_scan_add(scan, c(1L, 2L), c(1L, 1L), c(1, 1))
  expect_warning(
    ns$.mx_presolve_map(scan, c("==", ">="), c(0, 1), 0, Inf, singletons = TRUE),
    "crossing bounds"
  )
})

test_that("the fixture solves to the same optimum with single-entry rows dropped", {
  skip_on_cran()
  skip_if_not_installed("highs")
  data(example_models, package = "multimod")
  m <- example_models$energyRt$multimod
  lp <- model_to_lp(m)
  rows_of <- function(f) sum(grepl("^ [ELG]  r", readLines(f)))
  for (engine in c("r", "native")) {
    d <- withr::local_tempdir()
    d0 <- withr::local_tempdir()
    withr::with_options(list(multimod.engine = engine), {
      write_mps(m, file.path(d0, "model.mps"), stream = TRUE, presolve = TRUE)
      write_mps(m, file.path(d, "model.mps"), stream = TRUE, presolve = TRUE, singletons = TRUE)
    })
    expect_lt(rows_of(file.path(d, "model.mps")), rows_of(file.path(d0, "model.mps")))
    solve_mps(file.path(d, "model.mps"))
    s <- read_mps_solution(file.path(d, "model.sol"), index_dir = d, solver = "highs")
    x <- s$primal$value
    expect_equal(length(x), ncol(lp$A))
    expect_false(anyNA(x))
    expect_equal(s$objective, 46398.4234209742, tolerance = 1e-6)
    expect_equal(sum(lp$obj * x), 46398.4234209742, tolerance = 1e-6)
    ax <- as.numeric(lp$A %*% x)
    expect_lt(max(pmax(lp$row_lo - ax, ax - lp$row_up, 0)), 1e-6)
    expect_lt(max(pmax(lp$col_lo - x, x - lp$col_up, 0)), 1e-9)
    # a row written as a bound has the activity its column gives it
    expect_equal(s$dual$value, ax, tolerance = 1e-6)
  }
})

test_that("bounds from a >= and a <= row one rounding apart become one fixed value", {
  ns <- asNamespace("multimod")
  # x1 >= b and x1 <= b - 1 ulp, as two stocks calculated separately give them
  b <- 4602.6340225
  b_up <- b - 2 * .Machine$double.eps * b
  expect_gt(b, b_up)
  scan <- ns$mm_scan_open(2, 1, 4L, c(2L, 2L), 1L)
  ns$mm_scan_add(scan, c(1L, 2L), c(1L, 1L), c(1, 1))
  expect_no_warning(
    m <- ns$.mx_presolve_map(scan, c(">=", "<="), c(b, b_up), 0, Inf, singletons = TRUE, full = TRUE)
  )
  expect_identical(m$col_lo[1], m$col_up[1])
  expect_equal(m$col_lo[1], b, tolerance = 1e-12)
})

# s = 2;  k - s = 0;  a1 - 0.5 k <= 0;  a2 - 0.25 k <= 0;  a1 + a2 + u >= 3
# min 0.3 s + a1 + 2 a2 + 10 u, written and solved with or without the
# presolve: s is fixed by its row, k by the row s leaves with one entry
fixed_lp <- function(dir, reduce, maximum = FALSE) {
  ns <- asNamespace("multimod")
  i <- c(1L, 2L, 2L, 3L, 3L, 4L, 4L, 5L, 5L, 5L)
  j <- c(1L, 2L, 1L, 3L, 2L, 4L, 2L, 3L, 4L, 5L)
  x <- c(1, 1, -1, 1, -0.5, 1, -0.25, 1, 1, 1)
  sense <- c("==", "==", "<=", "<=", ">=")
  rhs <- c(2, 0, 0, 0, 3)
  cost <- c(0.3, 0, 1, 2, 10) * (if (maximum) -1 else 1)
  ci <- data.table::data.table(j = 1:5, symbol = c("s", "k", "a", "a", "u"), lo = 0, up = Inf, vtype = "positive")
  ri <- data.table::data.table(i = 1:5, symbol = c("fix", "cap", "lim", "lim", "dem"), sense = sense, rhs = rhs)
  sink <- ns$mm_sink_open(file.path(dir, "parts"), 2L, 5, 5)
  elim <- NULL
  map <- NULL
  fixed <- NULL
  offset <- 0
  if (reduce) {
    scan <- ns$mm_scan_open(5, 5, 4L, ifelse(sense == "==" & rhs == 0, 1L, 2L), 1L)
    ns$mm_scan_attach(scan, sink)
    ns$mm_scan_add(scan, i, j, x)
    ns$mm_sink_close(sink)
    pm <- ns$.mx_presolve_map(scan, sense, rhs, ci$lo, ci$up, singletons = TRUE)
    map <- pm$map
    elim <- pm$eliminated
    ns$mm_sink_remap(sink, map, 1e-12)
    fx <- ns$mm_sink_fixed(sink, as.double(rhs), 1e-12)
    ri$shift <- fx$shift
    fixed <- data.table::data.table(row = fx$row, col = fx$col, coef = fx$x)
    rs <- ns$mm_map_resolve(map, 1:5)
    offset <- sum(cost * rs$value)
    k <- which(rs$root > 0L)
    fixed <- rbind(fixed, data.table::data.table(row = 0L, col = rs$root[k], coef = cost[k] * rs$mult[k]))
    ci$jred <- ns$mm_map_positions(map, "col")
    ri$ired <- ns$mm_map_positions(map, "row")
    ri$bcol <- NA_integer_
    ri$bcoef <- NA_real_
    ri$bcol[pm$rowbounds$row] <- pm$rowbounds$col
    ri$bcoef[pm$rowbounds$row] <- pm$rowbounds$coef
  } else {
    ns$mm_sink_write(sink, i, j, x)
    ns$mm_sink_close(sink)
  }
  ns$mm_mps_write(
    file.path(dir, "model.mps"), sink, map, match(sense, c("==", "<=", ">=")) - 1L, rhs,
    1:5, cost, ci$lo, ci$up, maximum, 1e-12
  )
  ns$.write_index_tables(ci, ri, elim, dir, "model", "csv",
    objective = list(symbol = "obj", sense = if (maximum) "max" else "min", offset = offset, flattened = TRUE),
    fixed = fixed
  )
  solve_mps(file.path(dir, "model.mps"))
  s <- read_mps_solution(file.path(dir, "model.sol"), index_dir = dir, format = "csv", solver = "highs")
  s$eliminated <- elim
  s
}

test_that("a column fixed at a value leaves the LP and its entries move to the right-hand sides", {
  ns <- asNamespace("multimod")
  sense <- c("==", "<=", "<=", ">=")
  rhs <- c(2, 0, 0, 3)
  scan <- ns$mm_scan_open(4, 4, 4L, ifelse(sense == "==" & rhs == 0, 1L, 2L), 1L)
  ns$mm_scan_add(
    scan, c(1L, 2L, 2L, 3L, 3L, 4L, 4L, 4L), c(1L, 2L, 1L, 3L, 1L, 2L, 3L, 4L),
    c(1, 1, -0.5, 1, -0.25, 1, 1, 1)
  )
  m <- ns$.mx_presolve_map(scan, sense, rhs, rep(0, 4), rep(Inf, 4), full = TRUE, singletons = TRUE)
  # s is fixed at 2; the two limits are bounds a1 <= 1 and a2 <= 0.5
  expect_equal(m$eliminated$col, 1L)
  expect_true(is.na(m$eliminated$ref))
  expect_equal(m$eliminated$cst, 2)
  expect_setequal(m$rowbounds$row, 1:3)
  expect_equal(m$col_up[2:3], c(1, 0.5))
  expect_identical(m$ired, c(0L, 0L, 0L, 1L))
  expect_identical(m$jred, c(0L, 1L, 2L, 3L))
  # the map holds the value of a fixed column in place of a factor
  expect_identical(m$ref[1], 0L)
  expect_equal(m$coef[1], 2)
})

test_that("a column the model's own bounds fix is eliminated like one a row fixes", {
  ns <- asNamespace("multimod")
  # x1 in [3, 3];  x2 - 2 x1 <= 0;  x1 + x2 + x3 = 0
  sense <- c("<=", "==")
  scan <- ns$mm_scan_open(2, 3, 4L, c(2L, 1L), 1L)
  ns$mm_scan_add(scan, c(1L, 1L, 2L, 2L, 2L), c(2L, 1L, 1L, 2L, 3L), c(1, -2, 1, 1, 1))
  m <- ns$.mx_presolve_map(scan, sense, c(0, 0), c(3, 0, -Inf), c(3, Inf, Inf),
    full = TRUE, singletons = TRUE
  )
  fx <- m$eliminated[is.na(m$eliminated$ref)]
  expect_equal(fx$col, 1L)
  expect_equal(fx$cst, 3)
  expect_equal(m$rowbounds$row, 1L)
  expect_equal(m$col_up[2], 6)
  # the equality has a right-hand side now and is no doubleton
  expect_identical(m$ired, c(0L, 1L))
  expect_identical(m$jred, c(0L, 1L, 2L))
})

test_that("the solution and the duals of a fixed column's rows are those of the full LP", {
  skip_on_cran()
  skip_if_not_installed("highs")
  for (maximum in c(FALSE, TRUE)) {
    a <- fixed_lp(withr::local_tempdir(), FALSE, maximum)
    b <- fixed_lp(withr::local_tempdir(), TRUE, maximum)
    expect_equal(b$eliminated$cst, c(2, 2))
    expect_equal(b$objective, a$objective)
    expect_equal(abs(b$objective), 17.6)
    expect_equal(b$primal$value, c(2, 2, 1, 0.5, 1.5))
    expect_equal(b$dual$value, a$dual$value)
    expect_equal(b$dual$marginal, a$dual$marginal)
    expect_equal(abs(b$dual$marginal), c(6.2, 6.5, 9, 8, 10))
    expect_equal(b$primal$reduced_cost[1:2], c(0, 0))
  }
})

# s = a;  t = b;  w = a + b (as stored);  s + t - w = 0: every column is fixed,
# and what the last row keeps is the rounding of a + b - (a + b)
test_that("a right-hand side that is rounding of the fixed columns is written as zero", {
  ns <- asNamespace("multimod")
  a <- 100000.1; b <- 200000.2; w <- 300000.3
  res <- a + b - w
  skip_if(res == 0 || abs(res) < 1e-12, "no rounding remainder on this platform")
  i <- c(1L, 2L, 3L, 4L, 4L, 4L)
  j <- c(1L, 2L, 3L, 1L, 2L, 3L)
  x <- c(1, 1, 1, 1, 1, -1)
  sense <- rep("==", 4)
  rhs <- c(a, b, w, 0)
  run <- function(rel) {
    dir <- tempfile("mm_settle_"); dir.create(dir); on.exit(unlink(dir, recursive = TRUE))
    sink <- ns$mm_sink_open(file.path(dir, "parts"), 2L, 4, 3)
    scan <- ns$mm_scan_open(4, 3, 4L, ifelse(sense == "==" & rhs == 0, 1L, 2L), 1L)
    ns$mm_scan_attach(scan, sink)
    ns$mm_scan_add(scan, i, j, x)
    ns$mm_sink_close(sink)
    pm <- ns$.mx_presolve_map(scan, sense, rhs, rep(0, 3), rep(Inf, 3), singletons = TRUE)
    ns$mm_sink_remap(sink, pm$map, 1e-12)
    fx <- ns$mm_sink_fixed(sink, as.double(rhs), rel)
    list(settled = fx$settled, left = rhs[4] + fx$shift[4])
  }
  on <- run(1e-12)
  expect_equal(on$settled, 1)
  expect_identical(on$left, 0)
  # a remainder that is not rounding stays
  off <- run(0)
  expect_equal(off$settled, 0)
  expect_equal(off$left, -res)
})
