# =============================================================================
# Proportional columns within a block of rows written on their sum
# =============================================================================

# ten demand rows  p_h x1 + 1.6 p_h x2 + q_h x3 + u_h >= 3  (one block) and a
# limit  x1 + x2 <= 2;  min 5 x1 + 7 x2 + 6 x3 + 10 sum u
agg_lp <- function() {
  p <- c(0.2, 0.5, 0.9, 1.0, 0.7, 0.3, 0.1, 0.6, 0.8, 0.4)
  q <- c(0.9, 0.1, 0.3, 0.2, 0.6, 0.8, 1.0, 0.5, 0.1, 0.7)
  h <- seq_along(p)
  list(
    i = c(h, h, h, h, 11L, 11L),
    j = c(rep(1L, 10), rep(2L, 10), rep(3L, 10), 3L + h, 1L, 2L),
    x = c(p, 1.6 * p, q, rep(1, 10), 1, 1),
    sense = c(rep(">=", 10), "<="), rhs = c(rep(3, 10), 2),
    cost = c(5, 7, 6, rep(10, 10)),
    block = c(rep(1L, 10), 2L)
  )
}

agg_solve <- function(dir, aggregate) {
  ns <- asNamespace("multimod")
  l <- agg_lp()
  ci <- data.table::data.table(j = 1:13, symbol = c("x", "x", "y", rep("u", 10)), lo = 0, up = Inf, vtype = "positive")
  ri <- data.table::data.table(i = 1:11, symbol = c(rep("dem", 10), "lim"), sense = l$sense, rhs = l$rhs)
  sink <- ns$mm_sink_open(file.path(dir, "parts"), 3L, 11, 13)
  ns$mm_sink_write(sink, l$i, l$j, l$x)
  ns$mm_sink_close(sink)
  ag <- NULL
  if (aggregate) {
    a <- ns$mm_sink_aggregate(sink, l$block, 8L, 1e-12)
    ag <- data.table::data.table(group = a$group, col = a$col, factor = a$factor)
    attr(ag, "removed") <- a$removed
  }
  ns$mm_mps_write(
    file.path(dir, "model.mps"), sink, NULL, match(l$sense, c("==", "<=", ">=")) - 1L, l$rhs,
    1:13, l$cost, ci$lo, ci$up, FALSE, 1e-12
  )
  ns$.write_index_tables(ci, ri, NULL, dir, "model", "csv", aggregated = ag)
  solve_mps(file.path(dir, "model.mps"))
  s <- read_mps_solution(file.path(dir, "model.sol"), index_dir = dir, format = "csv", solver = "highs")
  s$aggregated <- ag
  s$mps <- readLines(file.path(dir, "model.mps"))
  s
}

test_that("proportional columns of a block are written on one new column", {
  ns <- asNamespace("multimod")
  l <- agg_lp()
  d <- withr::local_tempdir()
  sink <- ns$mm_sink_open(file.path(d, "parts"), 3L, 11, 13)
  ns$mm_sink_write(sink, l$i, l$j, l$x)
  ns$mm_sink_close(sink)
  a <- ns$mm_sink_aggregate(sink, l$block, 8L, 1e-12)
  expect_equal(a$groups, 1)
  expect_equal(a$col, 1:2)
  expect_equal(a$factor, c(1, 1.6))
  # twenty entries become ten on the new column, and the new row holds three
  expect_equal(a$removed, 20 - 10 - 3)
  # a second pass is refused
  expect_error(ns$mm_sink_aggregate(sink, c(l$block, 0L), 8L, 1e-12), "aggregated already")
})

test_that("columns that are not proportional, or too short, are left alone", {
  ns <- asNamespace("multimod")
  l <- agg_lp()
  d <- withr::local_tempdir()
  l$x[13] <- l$x[13] * (1 + 1e-6)
  sink <- ns$mm_sink_open(file.path(d, "parts"), 3L, 11, 13)
  ns$mm_sink_write(sink, l$i, l$j, l$x)
  ns$mm_sink_close(sink)
  expect_equal(ns$mm_sink_aggregate(sink, l$block, 8L, 1e-12)$groups, 0)
  d2 <- withr::local_tempdir()
  l <- agg_lp()
  sink <- ns$mm_sink_open(file.path(d2, "parts"), 3L, 11, 13)
  ns$mm_sink_write(sink, l$i, l$j, l$x)
  ns$mm_sink_close(sink)
  expect_equal(ns$mm_sink_aggregate(sink, l$block, 11L, 1e-12)$groups, 0)
})

test_that("the solution and the duals are those of the LP as built", {
  skip_on_cran()
  skip_if_not_installed("highs")
  a <- agg_solve(withr::local_tempdir(), FALSE)
  b <- agg_solve(withr::local_tempdir(), TRUE)
  expect_equal(nrow(b$aggregated), 2L)
  # one more row and one more column in the file, free
  expect_equal(sum(grepl("^ [ELG]  r", b$mps)), sum(grepl("^ [ELG]  r", a$mps)) + 1L)
  expect_true(any(grepl("^ FR BND  c13$", b$mps)))
  expect_equal(b$objective, a$objective)
  expect_equal(nrow(b$primal), 13L)
  expect_equal(nrow(b$dual), 11L)
  expect_equal(b$primal$value, a$primal$value)
  expect_equal(b$primal$reduced_cost, a$primal$reduced_cost)
  expect_equal(b$dual$value, a$dual$value)
  expect_equal(b$dual$marginal, a$dual$marginal)
})

test_that("a block is the rows of an equation that share every index but the last", {
  ri <- data.frame(
    symbol = c("a", "a", "a", "b", "b", "c"),
    i1 = c(1L, 1L, 2L, 1L, 1L, NA), i2 = c(1L, 2L, 1L, NA, NA, NA),
    ired = c(1L, 2L, 3L, NA, 4L, 5L)
  )
  # a[1, .] is one block, a[2, .] another; b and c have one each; the dropped
  # row has none
  expect_identical(multimod:::.mx_row_blocks(ri, ri$ired), c(1L, 1L, 2L, 3L, 4L))
})
