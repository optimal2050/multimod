# The LP matrix as a table (`lp_cells()`) and as a picture (`gg_lp()`), on the
# toy model: 9 rows x 13 columns, 29 non-zeros.

toy_lp <- function() model_to_lp(example_models$toy)

test_that("the LP carries the mm_lp class and stays a list", {
  lp <- toy_lp()
  expect_s3_class(lp, "mm_lp")
  expect_true(is.list(lp))
  expect_equal(dim(lp$A), c(9L, 13L))
  expect_output(print(lp), "9 rows x 13 columns, 29 non-zeros")
})

test_that("lp_cells() returns every non-zero with its names", {
  lp <- toy_lp()
  cells <- lp_cells(lp)
  expect_s3_class(cells, "data.table")
  expect_equal(nrow(cells), length(lp$A@x))
  expect_equal(cells$value, lp$A[cbind(cells$i, cells$j)])
  expect_equal(cells$equation, lp$row_index$symbol[cells$i])
  expect_equal(cells$variable, lp$col_index$symbol[cells$j])
  expect_true(all(c("eq.tech", "eq.region", "var.tech", "var.region") %in% names(cells)))
  expect_equal(attr(cells, "full"), c(9L, 13L, 29L))
})

test_that("equations and variables select by name and by regular expression", {
  lp <- toy_lp()
  cap <- lp_cells(lp, equations = "eqCapLim")
  expect_equal(unique(cap$equation), "eqCapLim")
  expect_equal(nrow(cap), 12L)
  expect_setequal(unique(cap$variable), c("vCap", "vGen"))
  rx <- lp_cells(lp, equations = "^eqC")
  expect_setequal(unique(rx$equation), c("eqCapLim", "eqCost"))
  gen <- lp_cells(lp, variables = "vGen")
  expect_equal(unique(gen$variable), "vGen")
  expect_error(lp_cells(lp, equations = "nothing"), "matches no symbol")
})

test_that("where narrows by set element and keeps symbols without the set", {
  lp <- toy_lp()
  north <- lp_cells(lp, equations = "eqCapLim", where = list(region = "north"))
  expect_equal(nrow(north), 6L)
  expect_equal(unique(north[["eq.region"]]), "north")
  expect_equal(unique(north[["var.region"]]), "north")
  loose <- lp_cells(lp, where = list(tech = "wind"), drop_empty = FALSE)
  expect_true("eqDemand" %in% attr(loose, "row_symbol"))
  strict <- lp_cells(lp, where = list(tech = "wind"), where_strict = TRUE, drop_empty = FALSE)
  expect_false("eqDemand" %in% attr(strict, "row_symbol"))
  expect_error(lp_cells(lp, where = list(nosuchset = "a")), "indexed by")
  expect_error(
    lp_cells(lp, where = list(region = "east"), where_strict = TRUE),
    "leaves no"
  )
  only_cost <- lp_cells(lp, where = list(region = "east"))
  expect_equal(unique(only_cost$equation), "eqCost")
  expect_error(lp_cells(lp, where = list("north")), "named list")
})

test_that("rows and cols select positions, two increasing numbers a range", {
  lp <- toy_lp()
  part <- lp_cells(lp, rows = c(1, 6), cols = c(7, 12))
  expect_equal(attr(part, "nrow"), 6L)
  expect_equal(attr(part, "ncol"), 6L)
  expect_equal(sort(unique(part$i)), 1:6)
  expect_equal(nrow(part), 6L)
  one <- lp_cells(lp, rows = 9L)
  expect_equal(unique(one$equation), "eqCost")
  expect_error(lp_cells(lp, rows = 99L), "selects nothing")
})

test_that("drop_empty removes untouched rows and columns only when narrowing", {
  lp <- toy_lp()
  expect_equal(attr(lp_cells(lp), "ncol"), 13L)
  dem <- lp_cells(lp, equations = "eqDemand")
  expect_equal(attr(dem, "ncol"), 6L)
  kept <- lp_cells(lp, equations = "eqDemand", drop_empty = FALSE)
  expect_equal(attr(kept, "ncol"), 13L)
  expect_equal(nrow(dem), nrow(kept))
})

test_that("ordering permutes rows and columns and keeps the non-zeros", {
  lp <- toy_lp()
  ref <- lp_cells(lp)
  for (o in list(list("nnz", NULL), list("set", "region"))) {
    got <- lp_cells(lp, order = o[[1]], order_by = o[[2]])
    expect_equal(nrow(got), nrow(ref))
    expect_equal(got$value, lp$A[cbind(got$i, got$j)])
    expect_setequal(paste(got$i, got$j), paste(ref$i, ref$j))
  }
  by_region <- lp_cells(lp, equations = "eqCapLim", order = "set", order_by = "region")
  first <- by_region[!duplicated(by_region$row)][order(row)]
  expect_equal(first[["eq.region"]], rep(c("north", "south"), each = 3L))
  expect_error(lp_cells(lp, order = "set"), "order_by")
})

test_that("gg_lp() returns a ggplot for every colour, selection and binning", {
  skip_if_not_installed("ggplot2")
  lp <- toy_lp()
  for (colour in c("magnitude", "sign", "equation", "variable", "none")) {
    expect_s3_class(gg_lp(lp, colour = colour), "ggplot")
  }
  expect_s3_class(gg_lp(lp, equations = "eqCapLim", where = list(region = "north")), "ggplot")
  expect_s3_class(gg_lp(lp, labels = FALSE, order = "nnz"), "ggplot")
  binned <- gg_lp(lp, bins = 4)
  expect_s3_class(binned, "ggplot")
  expect_equal(sum(binned$data$n), 29L)
  expect_message(gg_lp(lp, bins = 4, colour = "sign"), "binned")
  expect_s3_class(ggplot2::autoplot(lp), "ggplot")
  expect_s3_class(gg_lp(example_models$toy), "ggplot")
})

test_that("gg_lp() draws the bundled energy model as points", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  big <- model_to_lp(example_models$energyRt$multimod)
  p <- gg_lp(big)
  expect_s3_class(p, "ggplot")
  expect_equal(nrow(p$data), length(big$A@x))
  expect_s3_class(ggplot2::ggplot_build(p), "ggplot_built")
})
