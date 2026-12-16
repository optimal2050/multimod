# solve_mps(): solvers and places. The commands are checked as data; only the
# in-process HiGHS solve runs here.

test_that("an unsupported solver/place pair is refused with the list", {
  f <- tempfile(fileext = ".mps")
  writeLines("NAME x", f)
  on.exit(unlink(f))
  expect_error(solve_mps(f, solver = "highs", where = "remote"), "should be one of")
  expect_error(
    solve_mps(f, solver = "julia_highs", where = "wsl"),
    "does not run where = 'wsl'.*cuopt/wsl\\.$"
  )
})

test_that("control must be a named list", {
  f <- tempfile(fileext = ".mps")
  writeLines("NAME x", f)
  on.exit(unlink(f))
  expect_error(solve_mps(f, control = list(1)), "named list")
})

test_that("cuopt_cli arguments carry method, time limit, presolve and flags", {
  a <- multimod:::.cuopt_cli_args(
    "/job/m.mps.gz", "/tmp/model.sol",
    list(
      method = 1L, time_limit = 30000,
      presolve = FALSE,
      options = "--crossover 1"
    )
  )
  expect_identical(a, c(
    "/job/m.mps.gz", "--solution-file", "/tmp/model.sol",
    "--method", "1", "--time-limit", "30000",
    "--presolve", "0", "--crossover", "1"
  ))
  # defaults: PDLP, no time limit set here
  expect_identical(multimod:::.cuopt_options(list()), c("--method", "1"))
})

test_that("Windows paths map to WSL mounts", {
  expect_identical(multimod:::.wsl_path("/already/linux"), "/already/linux")
  p <- multimod:::.wsl_path("C:/Users/x/model.mps")
  expect_identical(p, "/mnt/c/Users/x/model.mps")
})

test_that("the WSL user comes from control, then the environment", {
  withr::local_envvar(MULTIMOD_WSL_USER = "")
  expect_identical(multimod:::.wsl_user_args(list()), character(0))
  expect_identical(multimod:::.wsl_user_args(list(wsl_user = "os")), c("-u", "os"))
  withr::local_envvar(MULTIMOD_WSL_USER = "me")
  expect_identical(multimod:::.wsl_user_args(list()), c("-u", "me"))
})

test_that("the cuOpt header gives status and objective, plain or gzipped", {
  f <- tempfile(fileext = ".sol")
  on.exit(unlink(c(f, paste0(f, ".gz"))))
  writeLines(c("# Status: Optimal", "# Objective value: 36880.25", "c0 1", "c1 0"), f)
  h <- multimod:::.cuopt_sol_header(f)
  expect_identical(h$status, "Optimal")
  expect_equal(h$objective, 36880.25)
  con <- gzfile(paste0(f, ".gz"), "w")
  writeLines(readLines(f), con)
  close(con)
  expect_identical(multimod:::.cuopt_sol_header(paste0(f, ".gz"))$status, "Optimal")
  expect_error(
    multimod:::.check_cuopt_status(list(status = "TimeLimit"), TRUE, "local"),
    "not optimal"
  )
})

test_that("a named solution is placed by name; a missing entry is an error", {
  v <- multimod:::.place_by_name(
    c("x(b)", "x(a)"), c("x(a)", "x(b)", "ONE_VAR_CONSTANT"),
    c(1, 2, 1), "column"
  )
  expect_identical(v, c(2, 1))
  expect_error(
    multimod:::.place_by_name("x(c)", c("x(a)"), 1, "column"),
    "not in the solution, e.g. 'x\\(c\\)'"
  )
  expect_error(
    multimod:::.place_by_name("x(a)", c("x(a)", "x(a)"), 1:2, "column"),
    "more than once"
  )
  expect_identical(multimod:::.place_by_name("r", character(0), numeric(0), "row"), NA_real_)
})

test_that("read_mps_solution decodes a named matrix through its name tables", {
  d <- withr::local_tempdir()
  ci <- data.table::data.table(
    symbol = c("vX", "vX", "vY"), name = c("vX(a)", "vX(b)", "vY"),
    i1 = c("a", "b", NA)
  )
  ri <- data.table::data.table(symbol = "eqC", name = "c_e_eqC_", i1 = NA_character_)
  sol <- list(
    objective = 3, status = "Optimal",
    columns = data.frame(name = c("vY", "vX(b)", "vX(a)"), primal = c(3, 2, 1), dual = NA_real_),
    rows = data.frame(name = "c_e_eqC_", primal = 5, dual = 0.5)
  )
  s <- read_mps_solution(sol, col_index = ci, row_index = ri)
  expect_identical(s$primal$value, c(1, 2, 3))
  expect_identical(s$dual$marginal, 0.5)
})

test_that("the Julia script reads, sets options, solves and writes", {
  j <- multimod:::.julia_highs_script(list(
    solver = "hipo", time_limit = 60,
    run_crossover = FALSE, threads = 4L
  ))
  expect_true(any(grepl('Highs_setStringOptionValue(h, "solver", "hipo")', j, fixed = TRUE)))
  expect_true(any(grepl('Highs_setDoubleOptionValue(h, "time_limit", 60)', j, fixed = TRUE)))
  expect_true(any(grepl('Highs_setBoolOptionValue(h, "run_crossover", 0)', j, fixed = TRUE)))
  expect_true(any(grepl('Highs_setIntOptionValue(h, "threads", 4)', j, fixed = TRUE)))
  expect_true(any(grepl("res = string(\"MMJULIA ", j, fixed = TRUE)))
  expect_true(any(grepl("println(io, res)", j, fixed = TRUE)))
  # the status is HiGHS' numeric code: functions beyond the C API's core differ
  # between HiGHS.jl versions
  expect_true("st = HiGHS.Highs_getModelStatus(h)" %in% j)
  expect_identical(multimod:::.highs_model_status("7"), "Optimal")
  expect_identical(multimod:::.highs_model_status(13), "Time limit reached")
  expect_identical(multimod:::.highs_model_status("99"), "status 99")
})

test_that("Julia solves the toy model to the HiGHS objective", {
  skip_on_cran()
  probe <- withr::local_tempfile(fileext = ".jl", lines = "using HiGHS")
  ok <- tryCatch(
    suppressWarnings(system2(get_multimod_julia(), shQuote(probe),
      stdout = FALSE, stderr = FALSE
    )) == 0,
    error = function(e) FALSE
  )
  if (!isTRUE(ok)) skip("Julia with HiGHS.jl not available")
  d <- withr::local_tempdir()
  f <- file.path(d, "model.mps")
  write_mps(example_models$toy, f, index_dir = d)
  h <- solve_mps(f, sol_file = file.path(d, "h.sol"))
  j <- solve_mps(f, sol_file = file.path(d, "j.sol"), solver = "julia_highs")
  expect_identical(j$status_message, "Optimal")
  expect_equal(j$objective, h$objective, tolerance = 1e-8)
})

test_that("a cuOpt warm start keeps Fast1 and falls back to Stable2 for any other mode", {
  pp <- function(options = NULL, warm = TRUE) {
    multimod:::.cuopt_py_params(list(options = options), warm)$pdlp_solver_mode
  }
  expect_equal(pp(), 1L)
  expect_equal(pp("--pdlp_solver_mode 3"), 3L)
  expect_equal(pp("--pdlp_solver_mode 1"), 1L)
  expect_equal(pp("--pdlp_solver_mode 4"), 1L)
  # without a warm start the mode is the caller's
  expect_equal(pp("--pdlp_solver_mode 4", warm = FALSE), 4)
  expect_null(pp(warm = FALSE))
})
