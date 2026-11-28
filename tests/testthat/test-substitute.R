# Definition equations substituted while the streamed matrix is built

.subst_solve <- function(m, sub, format = "parquet", presolve = FALSE) {
  d <- withr::local_tempdir(.local_envir = parent.frame())
  f <- file.path(d, "model.mps")
  withr::with_options(
    list(multimod.engine = "native"),
    write_mps(m, f, stream = TRUE, format = format, substitute = sub, presolve = presolve)
  )
  r <- solve_mps(f, verbose = FALSE)
  list(sol = read_mps_solution(r$sol_file, index_dir = d, format = format), dir = d)
}

# the decoded solution placed on the columns of the LP built without
# substitution: every variable is there, by label
.subst_full_x <- function(lp, p) {
  ci <- lp$col_index
  dn <- attr(ci, "dim_names")
  ic <- grep("^i[0-9]+$", names(ci), value = TRUE)
  key <- function(sym, cols) do.call(paste, c(list(sym), cols, sep = "\r"))
  ar <- vapply(dn, length, 1L)[ci$symbol]
  lab <- vapply(seq_len(nrow(ci)), function(r) {
    paste(c(ci$symbol[r], unlist(ci[r, ic, with = FALSE])[seq_len(ar[r])]), collapse = "\r")
  }, character(1))
  pd <- attr(p, "dim_names")
  x <- rep(NA_real_, nrow(ci))
  for (v in unique(p$symbol)) {
    t <- .solution_by_variable(p, v, pd)
    nm <- if (length(pd[[v]])) key(v, lapply(t[pd[[v]]], as.character)) else v
    x[match(nm, lab)] <- t$value
  }
  x
}

test_that("substituting a definition keeps the optimum and rebuilds the variable", {
  skip_on_cran()
  skip_if_not_installed("highs")
  skip_if_not_installed("arrow")
  m <- example_models$energyRt$multimod
  lp <- model_to_lp(m)
  for (pre in c(FALSE, TRUE)) {
    r <- .subst_solve(m, "eqTechActSng", presolve = pre)
    expect_true(file.exists(file.path(r$dir, "model_subst", "manifest.csv")))
    ri <- arrow::read_parquet(file.path(r$dir, "model_row_index.parquet"))
    expect_false("eqTechActSng" %in% ri$symbol)
    ci <- arrow::read_parquet(file.path(r$dir, "model_col_index.parquet"))
    expect_false("vTechOut" %in% ci$symbol)
    x <- .subst_full_x(lp, r$sol$primal)
    expect_false(anyNA(x))
    ax <- as.numeric(lp$A %*% x)
    expect_lt(max(pmax(lp$row_lo - ax, ax - lp$row_up, 0)), 1e-7)
    expect_equal(sum(lp$obj * x), r$sol$objective, tolerance = 1e-9)
  }
  base <- .subst_solve(m, NULL)
  expect_equal(r$sol$objective, base$sol$objective, tolerance = 1e-9)
  expect_false(dir.exists(file.path(base$dir, "model_subst")))
})

test_that("definitions referring to substituted variables are substituted in turn", {
  skip_on_cran()
  skip_if_not_installed("highs")
  skip_if_not_installed("arrow")
  m <- example_models$energyRt$multimod
  lp <- model_to_lp(m)
  defs <- c(
    "eqTechActSng", "eqTechOutTot", "eqTechInpTot", "eqStorageInpTot",
    "eqStorageOutTot", "eqSupOutTot", "eqImportTot", "eqExportTot", "eqDemInp"
  )
  r <- .subst_solve(m, defs, presolve = TRUE)
  x <- .subst_full_x(lp, r$sol$primal)
  expect_false(anyNA(x))
  ax <- as.numeric(lp$A %*% x)
  expect_lt(max(pmax(lp$row_lo - ax, ax - lp$row_up, 0)), 1e-7)
  expect_equal(sum(lp$obj * x), r$sol$objective, tolerance = 1e-9)
})

test_that("a definition rolled up over finer timeslices is composed through its levels", {
  skip_on_cran()
  skip_if_not_installed("highs")
  skip_if_not_installed("arrow")
  m <- example_models$energyRt$multimod
  lp <- model_to_lp(m)
  defs <- c(
    "eqTechActSng", "eqTechOutTot", "eqTechInpTot", "eqStorageInpTot",
    "eqStorageOutTot", "eqSupOutTot", "eqImportTot", "eqExportTot", "eqDemInp",
    "eqOutTot", "eqInpTot"
  )
  n_out <- sum(lp$row_index$symbol == "eqOutTot")
  for (pre in c(FALSE, TRUE)) {
    r <- .subst_solve(m, defs, presolve = pre)
    ri <- arrow::read_parquet(file.path(r$dir, "model_row_index.parquet"))
    ci <- arrow::read_parquet(file.path(r$dir, "model_col_index.parquet"))
    expect_false("eqInpTot" %in% ri$symbol)
    expect_false("vInpTot" %in% ci$symbol)
    # the output totals carrying a free emission total keep their row and
    # column (the definition does not imply vOutTot >= 0); the rest go
    kept <- sum(ri$symbol == "eqOutTot")
    expect_gt(kept, 0)
    expect_lt(kept, n_out)
    expect_equal(sum(ci$symbol == "vOutTot"), kept)
    # every row of the LP built without substitution holds at the decoded
    # solution, the roll-up rows included
    x <- .subst_full_x(lp, r$sol$primal)
    expect_false(anyNA(x))
    ax <- as.numeric(lp$A %*% x)
    expect_lt(max(pmax(lp$row_lo - ax, ax - lp$row_up, 0)), 1e-7)
    expect_equal(sum(lp$obj * x), r$sol$objective, tolerance = 1e-9)
  }
  base <- .subst_solve(m, NULL)
  expect_equal(r$sol$objective, base$sol$objective, tolerance = 1e-9)
})

test_that("a roll-up that refers back to a coarser timeslice is refused as cyclic", {
  m <- example_models$energyRt$multimod
  fam <- get_data(m, "mTimesliceFamily", type = "mapping")
  m <- update_mapping(
    m, "mTimesliceFamily",
    rbind(fam, data.frame(timeslice = "FAL_DAY", timeslicep = "FAL"))
  )
  # with a weight, or the term has no coefficient and no link
  agg <- get_data(m, "pTimesliceAgg")
  yrs <- unique(agg$year)
  m <- update_parameter(
    m, "pTimesliceAgg",
    rbind(agg, data.frame(year = yrs, timeslice = "FAL_DAY", timeslicep = "FAL", value = 1))
  )
  f <- file.path(withr::local_tempdir(), "model.mps")
  expect_error(write_mps(m, f, stream = TRUE, substitute = "eqOutTot"), "cyclic")
})

test_that("substitution decodes from every index format", {
  skip_if_not_installed("highs")
  skip_if_not_installed("arrow")
  m <- example_models$energyRt$multimod
  objs <- vapply(c("parquet", "ipc", "csv"), function(fmt) {
    r <- .subst_solve(m, "eqTechActSng", format = fmt)
    out <- .solution_by_variable(r$sol$primal, "vTechOut", attr(r$sol$primal, "dim_names"))
    expect_true(is.character(out$tech))
    expect_equal(nrow(out), nrow(get_data(m, "mvTechOut", type = "mapping")))
    r$sol$objective
  }, numeric(1))
  expect_equal(unname(objs), rep(objs[[1]], 3), tolerance = 1e-12)
})

test_that("deferred substituted variables are written as the expanded ones", {
  skip_if_not_installed("highs")
  skip_if_not_installed("arrow")
  m <- example_models$energyRt$multimod
  defs <- c("eqTechActSng", "eqTechOutTot", "eqTechInpTot", "eqDemInp")
  d <- withr::local_tempdir()
  f <- file.path(d, "model.mps")
  withr::with_options(
    list(multimod.engine = "native"),
    write_mps(m, f, stream = TRUE, substitute = defs)
  )
  r <- solve_mps(f, verbose = FALSE)
  out <- lapply(c("expand", "defer"), function(how) {
    s <- read_mps_solution(r$sol_file, index_dir = d, substituted = how)
    o <- file.path(d, how)
    write_energyrt_output(s, o, format = "parquet")
    list(s = s, o = o)
  })
  expect_false("vTechOut" %in% out[[2]]$s$primal$symbol)
  fa <- sort(list.files(out[[1]]$o))
  expect_identical(fa, sort(list.files(out[[2]]$o)))
  for (v in intersect(
    c("vTechOut", "vTechOutTot", "vTechInpTot", "vDemInp", "vTechAct"),
    sub("[.]parquet$", "", fa)
  )) {
    a <- as.data.frame(arrow::read_parquet(file.path(out[[1]]$o, paste0(v, ".parquet"))))
    b <- as.data.frame(arrow::read_parquet(file.path(out[[2]]$o, paste0(v, ".parquet"))))
    key <- function(x) x[do.call(order, x[setdiff(names(x), "value")]), , drop = FALSE]
    expect_equal(key(a), key(b), ignore_attr = TRUE, info = v)
  }
  rs <- lapply(out, function(x) read.csv(file.path(x$o, "raw_data_set.csv")))
  key <- function(x) x[order(x$set, x$value), ]
  expect_equal(key(rs[[1]]), key(rs[[2]]), ignore_attr = TRUE)
})

test_that("the objective's definitions are substituted and the objective written on the columns", {
  skip_on_cran()
  skip_if_not_installed("highs")
  skip_if_not_installed("arrow")
  m <- example_models$energyRt$multimod
  lp <- model_to_lp(m)
  chain <- objective_chain(m, stop_dims = "timeslice")
  expect_true(all(c("eqObjective", "eqCost") %in% chain))
  expect_false(any(c("eqOutTot", "eqTechActSng", "eqTechCap", "eqStorageOutCap", "eqTradeCap") %in% chain))
  expect_identical(chain[length(chain)], "eqObjective")
  for (pre in c(FALSE, TRUE)) {
    r <- .subst_solve(m, chain, presolve = pre)
    ci <- arrow::read_parquet(file.path(r$dir, "model_col_index.parquet"))
    ri <- arrow::read_parquet(file.path(r$dir, "model_row_index.parquet"))
    expect_false(any(c("vObjective", "vTotalCost") %in% ci$symbol))
    expect_false(any(c("eqObjective", "eqCost") %in% ri$symbol))
    ob <- read.csv(file.path(r$dir, "model_objective.csv"))
    expect_identical(ob$symbol, "vObjective")
    expect_true(ob$flattened)
    obj_lines <- grep("  Obj  ", readLines(file.path(r$dir, "model.mps")), value = TRUE)
    expect_gt(sum(!grepl("  Obj  0$", obj_lines)), 1L)
    x <- .subst_full_x(lp, r$sol$primal)
    expect_false(anyNA(x))
    ax <- as.numeric(lp$A %*% x)
    expect_lt(max(pmax(lp$row_lo - ax, ax - lp$row_up, 0)), 1e-7)
    expect_equal(sum(lp$obj * x), r$sol$objective, tolerance = 1e-9)
    vo <- .solution_by_variable(r$sol$primal, "vObjective", attr(r$sol$primal, "dim_names"))
    expect_equal(vo$value, r$sol$objective, tolerance = 1e-9)
  }
  base <- .subst_solve(m, NULL)
  expect_equal(r$sol$objective, base$sol$objective, tolerance = 1e-9)
  # the deferred decode writes the scalar from its parts
  d <- withr::local_tempdir()
  f <- file.path(d, "model.mps")
  withr::with_options(
    list(multimod.engine = "native"),
    write_mps(m, f, stream = TRUE, substitute = chain)
  )
  rs <- solve_mps(f, verbose = FALSE)
  s <- read_mps_solution(rs$sol_file, index_dir = d, substituted = "defer")
  write_energyrt_output(s, file.path(d, "out"), format = "parquet")
  vo <- as.data.frame(arrow::read_parquet(file.path(d, "out", "vObjective.parquet")))
  expect_equal(vo$value, s$objective, tolerance = 1e-9)
})

test_that("substitution refuses what it cannot substitute", {
  m <- example_models$energyRt$multimod
  f <- file.path(withr::local_tempdir(), "model.mps")
  expect_error(write_mps(m, f, stream = TRUE, substitute = "eqTechAfUp"), "not an equality")
  expect_error(write_mps(m, f, stream = TRUE, substitute = "eqNoSuch"), "no equation")
  expect_error(write_mps(m, f, substitute = "eqTechActSng"), "stream = TRUE")
})

# the example with one technology's availability bound made an equality: a
# definition of the activity carrying the weather product
.subst_fx_model <- function(m, tech = "EWIN") {
  d <- get_data(m, "meqTechAfUp", type = "mapping")
  fx <- d$tech %in% tech
  mp <- m$mappings$meqTechAfUp
  mp$name <- "meqTechAfFx"
  mp$data <- d[fx, , drop = FALSE]
  m$mappings$meqTechAfFx <- mp
  m$mappings$meqTechAfUp$data <- d[!fx, , drop = FALSE]
  eq <- m$equations$eqTechAfUp
  eq$name <- "eqTechAfFx"
  eq$relation <- "=="
  eq$domain$name <- "meqTechAfFx"
  m$equations$eqTechAfFx <- eq
  # weather for it, the year a wildcard as energyRt folds it
  wr <- m$mappings$mWeatherRegionAt$data
  tw <- m$mappings$mTechWeatherAfUp$data
  wth <- unique(tw$weather[tw$tech %in% tech])
  w <- expand.grid(
    weather = wth, region = unique(wr$regionp[wr$weather %in% wth]), year = NA_character_,
    timeslice = unique(d$timeslice), stringsAsFactors = FALSE
  )
  w$value <- 0.2 + 0.6 * ((seq_len(nrow(w)) * 0.37) %% 1)
  m$parameters$pWeather$data <- w
  m
}

test_that("a fixed availability with a weather product and a wildcard parameter is substituted", {
  skip_on_cran()
  skip_if_not_installed("highs")
  skip_if_not_installed("arrow")
  m <- .subst_fx_model(example_models$energyRt$multimod)
  lp <- model_to_lp(m)
  n_fx <- sum(lp$row_index$symbol == "eqTechAfFx")
  expect_gt(n_fx, 0)
  r <- .subst_solve(m, c("eqTechAfFx", "eqTechActSng"), presolve = TRUE)
  ri <- arrow::read_parquet(file.path(r$dir, "model_row_index.parquet"))
  expect_false("eqTechAfFx" %in% ri$symbol)
  man <- read.csv(file.path(r$dir, "model_subst", "manifest.csv"))
  expect_true("zero" %in% names(man))
  expect_equal(man$rows[man$variable == "vTechAct"], n_fx)
  expect_equal(man$zero[man$variable == "vTechAct"], 0)
  x <- .subst_full_x(lp, r$sol$primal)
  expect_false(anyNA(x))
  ax <- as.numeric(lp$A %*% x)
  expect_lt(max(pmax(lp$row_lo - ax, ax - lp$row_up, 0)), 1e-7)
  expect_equal(sum(lp$obj * x), r$sol$objective, tolerance = 1e-9)
  base <- .subst_solve(m, NULL)
  expect_equal(r$sol$objective, base$sol$objective, tolerance = 1e-9)
})

test_that("a streamed build records the symbols it read and built", {
  skip_if_not_installed("arrow")
  m <- example_models$energyRt$multimod
  f <- file.path(withr::local_tempdir(), "model.mps")
  write_mps(m, f, stream = TRUE, substitute = "eqTechActSng")
  inp <- read.csv(file.path(dirname(f), "model_symbols.csv"))
  expect_setequal(names(inp), c("kind", "name", "rows", "sum"))
  c2a <- inp[inp$name == "pTechCap2act", ]
  expect_equal(c2a$kind, "parameter")
  expect_equal(c2a$rows, nrow(m$parameters$pTechCap2act$data))
  expect_equal(c2a$sum, sum(m$parameters$pTechCap2act$data$value))
  expect_true("mTechInpComm" %in% inp$name[inp$kind == "mapping"])
  ri <- arrow::read_parquet(file.path(dirname(f), "model_row_index.parquet"))
  expect_equal(inp$rows[inp$kind == "equation" & inp$name == "eqTechSng2Sng"], sum(ri$symbol == "eqTechSng2Sng"))
  expect_false("vTechOut" %in% inp$name[inp$kind == "variable"])
})

test_that("a definition that is zero for a whole member is counted and reported", {
  skip_if_not_installed("arrow")
  m <- .subst_fx_model(example_models$energyRt$multimod)
  w <- m$parameters$pWeather$data
  w$value[w$weather == "WWIN"] <- 0
  m$parameters$pWeather$data <- w
  f <- file.path(withr::local_tempdir(), "model.mps")
  expect_message(
    write_mps(m, f, stream = TRUE, substitute = "eqTechAfFx", verbose = TRUE),
    "zero on every tuple of 1 of 1 members"
  )
  man <- read.csv(file.path(dirname(f), "model_subst", "manifest.csv"))
  expect_equal(man$zero, man$rows)
})

test_that("a plain definition that does not imply the lower bound keeps its rows", {
  skip_if_not_installed("arrow")
  m <- .subst_fx_model(example_models$energyRt$multimod)
  w <- m$parameters$pTechWeatherAfUp$data
  w$value[w$tech == "EWIN"] <- -1
  m$parameters$pTechWeatherAfUp$data <- w
  n_fx <- nrow(get_data(m, "meqTechAfFx", type = "mapping"))
  d <- withr::local_tempdir()
  write_mps(m, file.path(d, "model.mps"), stream = TRUE, substitute = "eqTechAfFx")
  ri <- arrow::read_parquet(file.path(d, "model_row_index.parquet"))
  expect_equal(sum(ri$symbol == "eqTechAfFx"), n_fx)
  expect_false(dir.exists(file.path(d, "model_subst")))
})

test_that("the check refuses written definitions that do not satisfy their equations", {
  skip_if_not_installed("arrow")
  m <- example_models$energyRt$multimod
  codes <- multimod:::.index_codes(TRUE)
  subst <- multimod:::.mx_subst_prepare(m, "eqTechActSng", codes)
  ci <- build_col_index(m, names = FALSE, codes = codes, exclude = multimod:::.mx_subst_exclude(subst))
  ri <- build_row_index(m, names = FALSE, codes = codes, skip = multimod:::.mx_subst_skip(subst))
  tr <- build_triplets(m, col_index = ci, row_index = ri, substitute = subst)
  d <- file.path(withr::local_tempdir(), "model_subst")
  multimod:::.mx_subst_export(attr(tr, "ctx"), as.numeric(ci$lo), d, "csv", 1e-12)
  chk <- multimod:::.mx_subst_check(m, subst, codes, ci, d, "csv", n = 200L)
  expect_equal(chk$variable, "vTechOut")
  expect_lt(chk$residual, 1e-9)
  tf <- list.files(file.path(d, "vTechOut"), pattern = "^terms-", full.names = TRUE)[1]
  tt <- read.csv(tf)
  tt$coef <- tt$coef * 2
  write.csv(tt, tf, row.names = FALSE)
  expect_error(
    multimod:::.mx_subst_check(m, subst, codes, ci, d, "csv", n = 200L),
    "does not satisfy 'eqTechActSng'"
  )
})
