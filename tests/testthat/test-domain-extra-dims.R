# A symbol declared over more dimensions than its mapping binds: the mapping
# gives the leading dimensions, each further one runs over its whole set.
# The reference is the same model with the mappings written out in full.

ded_model <- function(full) {
  techs <- c("coal", "gas", "wind")
  regions <- c("north", "south")
  ws <- c("w1", "w2")
  tr <- expand.grid(tech = techs, region = regions, stringsAsFactors = FALSE)
  trw <- merge(tr, data.frame(w = ws), by = NULL)
  avail <- trw[order(trw$w, trw$region, trw$tech), ]
  avail$value <- c(
    0.85, 0.90, 0.35, 0.85, 0.90, 0.25, # w1: coal, gas, wind by north, south
    0.85, 0.90, 0.20, 0.85, 0.90, 0.10 # w2
  )
  gen_dom <- if (full) "mTRW" else "mTR"
  dem_dom <- if (full) "mRW" else "mR"
  gen_map <- if (full) {
    ast_mapping("mTRW", dims = ast_dims("tech", "region", "w"))
  } else {
    ast_mapping("mTR", dims = ast_dims("tech", "region"))
  }
  dem_map <- if (full) {
    ast_mapping("mRW", dims = ast_dims("region", "w"))
  } else {
    ast_mapping("mR", dims = ast_dims("region"))
  }
  gen <- function() ast_variable("vGen", dims = ast_dims("tech", "region", "w"))
  cap <- function() ast_variable("vCap", dims = ast_dims("tech", "region"))
  m <- new_model(
    name = "ded", desc = "capacity shared by two operating cases",
    sets = list(
      tech = new_set("tech", data = techs),
      region = new_set("region", data = regions),
      w = new_set("w", data = ws)
    ),
    mappings = list(
      mTR = new_mapping("mTR", dims = c("tech", "region"), data = tr),
      mR = new_mapping("mR", dims = "region", data = data.frame(region = regions)),
      mTRW = new_mapping("mTRW", dims = c("tech", "region", "w"), data = trw),
      mRW = new_mapping("mRW",
        dims = c("region", "w"),
        data = merge(data.frame(region = regions), data.frame(w = ws), by = NULL)
      )
    ),
    parameters = list(
      pCapCost = new_parameter("pCapCost",
        dims = "tech",
        data = data.frame(tech = techs, value = c(120, 70, 90))
      ),
      pVarCost = new_parameter("pVarCost",
        dims = "tech",
        data = data.frame(tech = techs, value = c(30, 55, 0))
      ),
      pAvail = new_parameter("pAvail", dims = c("tech", "region", "w"), data = avail),
      pDemand = new_parameter("pDemand",
        dims = "region",
        data = data.frame(region = regions, value = c(1000, 600))
      ),
      pW = new_parameter("pW", dims = "w", data = data.frame(w = ws, value = c(0.5, 0.5)))
    ),
    variables = list(
      vCap = new_variable("vCap",
        dims = c("tech", "region"), domain = "mTR",
        vtype = "positive", bounds = list(lo = 0)
      ),
      vGen = new_variable("vGen",
        dims = c("tech", "region", "w"), domain = gen_dom,
        vtype = "positive", bounds = list(lo = 0)
      ),
      vCost = new_variable("vCost", dims = character(0))
    ),
    equations = list(
      eqCapLim = new_equation("eqCapLim",
        dims = c("tech", "region", "w"),
        lhs = gen(),
        rhs = ast_expression(
          "*",
          ast_parameter("pAvail", dims = ast_dims("tech", "region", "w")), cap()
        ),
        relation = "<=", domain = gen_map
      ),
      eqDemand = new_equation("eqDemand",
        dims = c("region", "w"),
        lhs = ast_sum(ast_dims("tech"), gen()),
        rhs = ast_parameter("pDemand", dims = ast_dims("region")),
        relation = ">=", domain = dem_map
      ),
      eqCost = new_equation("eqCost",
        dims = character(0),
        lhs = ast_variable("vCost", dims = ast_dims()),
        rhs = ast_expression(
          "+",
          ast_sum(
            ast_dims("tech", "region"),
            ast_expression("*", ast_parameter("pCapCost", dims = ast_dims("tech")), cap())
          ),
          ast_sum(
            ast_dims("tech", "region", "w"),
            ast_expression(
              "*", ast_parameter("pW", dims = ast_dims("w")),
              ast_expression("*", ast_parameter("pVarCost", dims = ast_dims("tech")), gen())
            )
          )
        ),
        relation = "=="
      )
    ),
    objectives = list(list(
      equation = "eqCost", variable = "vCost", sense = "minimize",
      model = "ded", optimization_problem = "LP"
    ))
  )
  add_index_aliases(m)
}

test_that("a variable takes the dimensions its mapping does not bind from their sets", {
  short <- build_col_index(ded_model(FALSE))
  full <- build_col_index(ded_model(TRUE))
  expect_equal(sum(short$symbol == "vGen"), 12L)
  expect_equal(sum(short$symbol == "vCap"), 6L)
  expect_setequal(short$name, full$name)
  expect_equal(attr(short, "dim_names")$vGen, c("tech", "region", "w"))
})

test_that("an equation takes them the same way", {
  short <- build_row_index(ded_model(FALSE))
  full <- build_row_index(ded_model(TRUE))
  expect_equal(sum(short$symbol == "eqCapLim"), 12L)
  expect_equal(sum(short$symbol == "eqDemand"), 4L)
  expect_setequal(short$name, full$name)
})

test_that("the LP equals the one with the mappings written out", {
  skip_if_not_installed("highs")
  short <- solve_highs(ded_model(FALSE), attach = FALSE)
  full <- solve_highs(ded_model(TRUE), attach = FALSE)
  expect_identical(short$status, full$status)
  expect_equal(short$objective, full$objective, tolerance = 1e-9)
  # the two operating cases differ, so the optimum is not a single-case one
  lp_s <- model_to_lp(ded_model(FALSE))
  lp_f <- model_to_lp(ded_model(TRUE))
  expect_equal(dim(lp_s$A), dim(lp_f$A))
  expect_equal(length(lp_s$A@x), length(lp_f$A@x))
})

test_that("a symbol declared over fewer dimensions than its mapping is refused", {
  m <- ded_model(FALSE)
  m$variables$vCap$domain <- "mTRW"
  expect_error(build_col_index(m), "declared over 2 dimension")
})

test_that("the native engine builds the same matrix", {
  m <- ded_model(FALSE)
  ref <- model_to_lp(m)
  op <- options(multimod.engine = "native")
  on.exit(options(op), add = TRUE)
  nat <- model_to_lp(m)
  expect_equal(dim(nat$A), dim(ref$A))
  expect_equal(as.matrix(nat$A), as.matrix(ref$A))
  expect_equal(nat$rhs, ref$rhs)
})

test_that("the streamed writer writes the same problem", {
  skip_if_not_installed("highs")
  m <- ded_model(FALSE)
  dir <- withr::local_tempdir()
  op <- options(multimod.engine = "native")
  on.exit(options(op), add = TRUE)
  f <- file.path(dir, "model.mps")
  write_mps(m, f, index_dir = dir, format = "parquet", stream = TRUE,
            presolve = FALSE, verbose = FALSE)
  x <- readLines(f)
  ref <- model_to_lp(m)
  rows <- grep("^ROWS", x); cols <- grep("^COLUMNS", x)
  # one N row for the objective beside the constraint rows
  expect_equal(cols - rows - 1L, nrow(ref$A) + 1L)
})

# A filter mapping: the symbol's tuples are those of its mapping, crossed with
# the further sets, that the filter holds. Here the second operating case does
# not exist in the north.
ded_gated <- function(full) {
  m <- ded_model(full)
  gate <- data.frame(region = c("north", "south", "south"), w = c("w1", "w1", "w2"))
  m$mappings$mGate <- new_mapping("mGate", dims = c("region", "w"), data = gate)
  if (full) {
    trw <- as.data.frame(m$mappings$mTRW$data)
    m$mappings$mTRW$data <- merge(trw, gate, by = c("region", "w"))[, names(trw)]
    m$mappings$mRW$data <- gate
    return(m)
  }
  m$variables$vGen$domain_filter <- "mGate"
  gated <- function(base) {
    ast_expression("and", base, ast_mapping("mGate", dims = ast_dims("region", "w")))
  }
  m$equations$eqCapLim$domain <- gated(m$equations$eqCapLim$domain)
  m$equations$eqDemand$domain <- gated(m$equations$eqDemand$domain)
  m
}

test_that("a filter mapping keeps the tuples it holds", {
  short_c <- build_col_index(ded_gated(FALSE))
  full_c <- build_col_index(ded_gated(TRUE))
  expect_equal(sum(short_c$symbol == "vGen"), 9L)
  expect_setequal(short_c$name, full_c$name)
  short_r <- build_row_index(ded_gated(FALSE))
  full_r <- build_row_index(ded_gated(TRUE))
  expect_equal(sum(short_r$symbol == "eqCapLim"), 9L)
  expect_equal(sum(short_r$symbol == "eqDemand"), 3L)
  expect_setequal(short_r$name, full_r$name)
})

test_that("the filtered LP equals the one written out, on both engines", {
  skip_if_not_installed("highs")
  short <- solve_highs(ded_gated(FALSE), attach = FALSE)
  full <- solve_highs(ded_gated(TRUE), attach = FALSE)
  expect_identical(short$status, full$status)
  expect_equal(short$objective, full$objective, tolerance = 1e-9)
  ref <- model_to_lp(ded_gated(TRUE))
  op <- options(multimod.engine = "native")
  on.exit(options(op), add = TRUE)
  nat <- model_to_lp(ded_gated(FALSE))
  expect_equal(dim(nat$A), dim(ref$A))
  expect_equal(length(nat$A@x), length(ref$A@x))
})

test_that("a filter that binds an index the symbol lacks is refused", {
  m <- ded_gated(FALSE)
  m$variables$vCap$domain_filter <- "mGate"
  expect_error(build_col_index(m), "not an index of the symbol")
})
