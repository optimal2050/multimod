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
