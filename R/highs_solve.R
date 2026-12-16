# =============================================================================
# LP assembly and in-process solving with HiGHS
# =============================================================================
#
# Turns a multimod model into the numeric arrays HiGHS wants, skipping the
# symbolic layer entirely. For large models the bottleneck is not the solver
# but the problem generator: Pyomo, GMPL and JuMP all expand indices and build
# an expression object per constraint. Here the sparsity comes from the model's
# own filtering maps and the matrix is assembled directly.
#
# Note on names: `highs::highs_model()` takes no row or column names, and
# `highs_write_model()` therefore emits positional ones (c0, r0, ...). That is
# part of why it is fast. The row/column index tables returned alongside carry
# the mapping back to (symbol, index tuple), and must travel with any .mps.
# =============================================================================

# values below `tol` in absolute value set to exactly 0 (infinite ones kept)
.zero_small <- function(x, tol) {
  if (is.null(x)) {
    return(x)
  }
  x[is.finite(x) & abs(x) < tol] <- 0
  x
}

#' Assemble a model into LP arrays
#'
#' @param model A multimod model with data attached.
#' @param col_index,row_index Optional index tables; built when not supplied.
#' @param on_duplicate Passed to [build_triplets()]; how to resolve a parameter
#'   that stores one index tuple with several distinct values.
#' @param verbose Logical; report progress.
#' @param index_names Logical; carry the readable `name` column in the index
#'   tables. Default `FALSE`: nothing on the solve/MPS/decode path reads the
#'   names, and on a large model they are the biggest single allocation of
#'   index building (one interned string per LP row and column).
#' @param on_empty_row What to do about equation rows that carry no
#'   coefficients. Such a row reads `0 <op> rhs`: it constrains nothing, yet
#'   the model still assembles and the solver still reports Optimal, for a
#'   problem other than the one intended. `"user_constraints"` (the default)
#'   refuses when a user constraint (an equation named `eqCns*`, the
#'   convention of energyRt models) is empty, since a relaxed user constraint
#'   changes the problem, and warns about any other empty rows. `"all"` refuses on any empty row, `"warn"` only warns,
#'   `"ignore"` says nothing.
#' @param chunk_rows Passed to [build_triplets()]: evaluate each equation over
#'   at most this many LP rows at a time. It bounds the pre-aggregation
#'   intermediate of a `sum()` (outer rows x inner tuples), which is the
#'   transient that dominates peak memory on a large full-year build. Slicing
#'   by row is exact -- each LP row's terms are independent, and the per-chunk
#'   triplets concatenate without renumbering.
#'
#' @return A list with
#'   `A` (a `Matrix::dgCMatrix`), `obj`, `row_lo`, `row_up`, `col_lo`, `col_up`,
#'   `maximum`, and the `row_index` / `col_index` used. Row bounds encode the
#'   constraint sense: `==` gives equal bounds, `<=` an upper bound only, `>=`
#'   a lower bound only.
#' @export
#' @examples
#' lp <- model_to_lp(example_models$toy)
#' dim(lp$A)
#' head(lp$row_index)
model_to_lp <- function(model, col_index = NULL, row_index = NULL,
                        on_duplicate = c("error", "last", "first"),
                        verbose = FALSE, index_names = FALSE,
                        on_empty_row = c(
                          "user_constraints", "all", "warn",
                          "ignore"
                        ),
                        chunk_rows = 1000000L) {
  on_duplicate <- match.arg(on_duplicate)
  on_empty_row <- match.arg(on_empty_row)
  stopifnot(inherits(model, "multimod") || inherits(model, "mm_model"))
  t0 <- Sys.time()
  if (verbose) message(format(t0, "[%H:%M:%S] "), "building matrix")
  model <- .mx_materialise_formulas(model, verbose = verbose)
  if (is.null(col_index)) {
    col_index <- build_col_index(model,
      verbose = verbose,
      names = index_names
    )
  }
  if (is.null(row_index)) {
    row_index <- build_row_index(model,
      verbose = verbose,
      names = index_names
    )
  }

  tr <- build_triplets(model,
    col_index = col_index, row_index = row_index,
    on_duplicate = on_duplicate, verbose = verbose,
    chunk_rows = chunk_rows
  )
  trip <- tr$triplets
  nrow_lp <- nrow(row_index)
  ncol_lp <- nrow(col_index)

  A <- Matrix::sparseMatrix(
    i = trip$i, j = trip$j, x = trip$coef,
    dims = c(nrow_lp, ncol_lp)
  )

  # right-hand side: equations with no constant term have rhs 0
  rhs <- rep(0, nrow_lp)
  if (nrow(tr$rhs)) rhs[tr$rhs$i] <- tr$rhs$rhs

  # floating-point remainders (stock x survival shares, 2e-17) are zeros; left
  # in they widen the right-hand-side range the solvers report and scale on
  ztol <- as.numeric(getOption("multimod.zero_tol", 1e-12))
  tiny <- function(x) sum(is.finite(x) & x != 0 & abs(x) < ztol)
  n_zeroed <- c(
    rhs = tiny(rhs), col_lo = tiny(col_index$lo),
    col_up = tiny(col_index$up)
  )
  rhs[abs(rhs) < ztol] <- 0
  # the row index carries the right-hand side it was built for; a shallow
  # rewrap keeps a caller-supplied table untouched
  row_index <- data.table::setDT(as.list(row_index))
  data.table::set(row_index, j = "rhs", value = rhs)
  sense <- row_index$sense
  row_lo <- ifelse(sense == "<=", -Inf, rhs)
  row_up <- ifelse(sense == ">=", Inf, rhs)

  obj_spec <- .lp_objective(model, col_index)

  lp <- list(
    A = A,
    obj = obj_spec$obj,
    row_lo = row_lo,
    row_up = row_up,
    col_lo = .zero_small(col_index$lo, ztol),
    col_up = .zero_small(col_index$up, ztol),
    maximum = obj_spec$maximum,
    objective_symbol = obj_spec$symbol,
    row_index = row_index,
    col_index = col_index
  )
  lp$zeroed <- n_zeroed
  if (sum(n_zeroed) > 0) {
    message(sprintf(
      paste0(
        "model_to_lp(): set to 0 values below %g: %d right-hand ",
        "side(s), %d lower and %d upper bound(s)"
      ),
      ztol, n_zeroed[["rhs"]], n_zeroed[["col_lo"]], n_zeroed[["col_up"]]
    ))
  }
  .check_empty_rows(lp, on_empty_row)
  if (verbose) {
    message(sprintf(
      "%sLP: %d rows x %d cols, %d nonzeros (%s %s), built in %.0f s",
      format(Sys.time(), "[%H:%M:%S] "),
      nrow_lp, ncol_lp, length(A@x),
      if (obj_spec$maximum) "maximise" else "minimise",
      obj_spec$symbol,
      as.numeric(difftime(Sys.time(), t0, units = "secs"))
    ))
  }
  class(lp) <- c("mm_lp", "list")
  lp
}

#' Refuse (or report) equation rows that carry no coefficients
#'
#' A row with no entries reads `0 <op> rhs` and binds nothing, but the model
#' assembles and the solver returns Optimal, so the failure is invisible - a
#' cap declared by such a row is silently absent from the problem.
#' @keywords internal
#' @noRd
.check_empty_rows <- function(lp, on_empty_row) {
  if (identical(on_empty_row, "ignore") || !nrow(lp$row_index)) {
    return(invisible())
  }
  empty <- setdiff(seq_len(nrow(lp$A)), unique(lp$A@i + 1L))
  .report_empty_rows(empty, lp$row_index, on_empty_row)
}

#' @keywords internal
#' @noRd
.report_empty_rows <- function(empty, row_index, on_empty_row) {
  if (identical(on_empty_row, "ignore") || !length(empty)) {
    return(invisible())
  }
  lp <- list(row_index = row_index)

  syms <- unique(lp$row_index$symbol[empty])
  user <- grep("^eqCns", syms, value = TRUE)
  fmt <- function(s) {
    n <- vapply(s, function(x) sum(lp$row_index$symbol[empty] == x), integer(1))
    paste0(sprintf("%s (%d row%s)", s, n, ifelse(n == 1, "", "s")),
      collapse = ", "
    )
  }
  msg <- function(s) {
    paste0(
      "model_to_lp(): ", length(empty), " equation row(s) carry no coefficients",
      " and so constrain nothing: ", fmt(s),
      ". A row like this still assembles and still solves to Optimal, so the",
      " result answers a different model. Check the gating maps and index names",
      " of the equation(s) named above; check_matrix_numbers() reports the same."
    )
  }

  fatal <- switch(on_empty_row,
    all = syms,
    user_constraints = user,
    warn = character()
  )
  if (length(fatal)) {
    stop(msg(fatal), if (identical(on_empty_row, "user_constraints") &&
      length(setdiff(syms, user))) {
      paste0(" Other empty rows: ", fmt(setdiff(syms, user)), ".")
    } else {
      ""
    },
    call. = FALSE
    )
  }
  warning(msg(syms), call. = FALSE)
  invisible()
}

#' Objective vector from the model's declared objective
#'
#' energyRt-style models minimise a single scalar variable (`vObjective`) that
#' a constraint defines, so the objective vector is an indicator on that column.
#' @keywords internal
#' @noRd
.lp_objective <- function(model, col_index) {
  o <- .lp_objective_symbol(model)
  vname <- o$symbol
  jj <- col_index$j[col_index$symbol == vname]
  if (!length(jj)) {
    stop(
      "model_to_lp: objective variable '", vname,
      "' has no column in the LP."
    )
  }
  if (length(jj) > 1L) {
    stop(
      "model_to_lp: objective variable '", vname, "' resolves to ",
      length(jj), " columns; expected a scalar."
    )
  }
  obj <- numeric(nrow(col_index))
  obj[jj] <- 1
  list(obj = obj, j = jj, maximum = o$maximum, symbol = vname)
}

#' The objective's variable and sense from the model's declaration
#' @keywords internal
#' @noRd
.lp_objective_symbol <- function(model) {
  objs <- model$objectives
  if (is.null(objs) || !length(objs)) {
    stop("model_to_lp: the model declares no objective (model$objectives is empty).")
  }
  o <- objs[[1]]
  vname <- o$variable
  if (is.null(vname) || !nzchar(vname)) {
    stop("model_to_lp: the objective does not name a variable.")
  }
  sense <- if (is.null(o$sense)) "minimize" else tolower(o$sense[1])
  list(symbol = vname, maximum = sense %in% c("max", "maximize", "maximise"))
}

#' Solve a model in-process with HiGHS
#'
#' Uses the solver-object interface rather than [highs::highs_solve()], because
#' only that path returns dual values (constraint marginals) as well as primal
#' levels.
#'
#' @param model A multimod model with data attached.
#' @param lp Optional pre-built LP from [model_to_lp()].
#' @param attach Logical; attach primal values back onto `model$variables` as a
#'   long data.frame with named index columns, matching what
#'   `read_csv_results()` produces so downstream readers keep working.
#' @param control Optional list of HiGHS options.
#' @param verbose Logical; report progress.
#'
#' @return A list with `objective`, `status`, `status_message`, `primal`
#'   (a `data.table` of `j`, symbol, index tuple and value), `dual` (per row),
#'   the `lp`, and - when `attach` is `TRUE` - the updated `model`.
#' @export
#' @examples
#' if (requireNamespace("highs", quietly = TRUE)) {
#'   r <- solve_highs(example_models$toy, attach = FALSE)
#'   r$objective
#' }
solve_highs <- function(model, lp = NULL, attach = TRUE, control = list(),
                        verbose = FALSE) {
  if (!requireNamespace("highs", quietly = TRUE)) {
    stop(
      "solve_highs() needs the 'highs' package. Install it with ",
      "install.packages(\"highs\")."
    )
  }
  if (is.null(lp)) lp <- model_to_lp(model, verbose = verbose)

  hm <- highs::highs_model(
    L = lp$obj, lower = lp$col_lo, upper = lp$col_up,
    A = lp$A, lhs = lp$row_lo, rhs = lp$row_up,
    maximum = isTRUE(lp$maximum)
  )
  solver <- highs::hi_new_solver(hm)
  if (length(control)) {
    for (nm in names(control)) highs::hi_solver_set_option(solver, nm, control[[nm]])
  }
  highs::hi_solver_run(solver)

  status <- highs::hi_solver_status(solver)
  msg <- highs::hi_solver_status_message(solver)
  sol <- highs::hi_solver_get_solution(solver)

  ci <- lp$col_index
  ri <- lp$row_index
  # Same shape as read_mps_solution(): index columns carried through so the
  # per-variable reshape and write_energyrt_output() work off either path.
  primal <- data.table::copy(ci)
  data.table::set(primal, j = "value", value = sol$col_value)
  data.table::set(primal,
    j = "reduced_cost",
    value = if (isTRUE(sol$dual_valid)) sol$col_dual else NA_real_
  )
  dual <- data.table::copy(ri)
  data.table::set(dual, j = "value", value = sol$row_value)
  data.table::set(dual,
    j = "marginal",
    value = if (isTRUE(sol$dual_valid)) sol$row_dual else NA_real_
  )
  data.table::setattr(primal, "dim_names", attr(ci, "dim_names"))

  objective <- sum(lp$obj * sol$col_value)
  if (verbose) {
    message(sprintf("HiGHS: %s, objective %.10f", msg, objective))
  }

  out <- list(
    objective = objective, status = status, status_message = msg,
    primal = primal, dual = dual, lp = lp
  )
  if (attach) out$model <- .attach_primal(model, ci, sol$col_value)
  out
}

#' Attach primal values back onto the model's variables
#'
#' Produces one long data.frame per variable with its real index columns, the
#' same shape `read_csv_results()` writes, so energyRt's `read_solution()` and
#' anything else downstream keeps working unchanged.
#' @keywords internal
#' @noRd
.attach_primal <- function(model, col_index, values) {
  dim_names <- attr(col_index, "dim_names")
  ci <- data.table::copy(col_index)
  data.table::set(ci, j = "value", value = as.numeric(values))

  for (nm in unique(ci$symbol)) {
    sol <- .solution_by_variable(ci, nm, dim_names, nonzero_only = FALSE)
    if (!is.null(sol)) model$variables[[nm]]$solution <- sol
  }
  model
}

#' Write a model to MPS, with the index tables needed to read results back
#'
#' HiGHS writes MPS quickly precisely because it does not carry symbolic names:
#' the file uses positional ones (`c0`, `r0`, ...). The row and column index
#' tables written alongside carry the mapping back to `(symbol, index tuple)`,
#' so a solution vector returned by a remote solver can be interpreted.
#'
#' **The `.mps` and its index files must travel together** - the file alone
#' cannot be mapped back to model symbols.
#'
#' @param model A multimod model with data attached.
#' @param file Path of the `.mps` file to write.
#' @param index_dir Directory for the index tables; defaults to the directory
#'   of `file`.
#' @param lp Optional pre-built LP from [model_to_lp()].
#' @param format Storage format for the index tables, passed to the package's
#'   `.save_dataframe()`: `"parquet"` (default; zstd level 3), `"ipc"` or
#'   `"csv"`.
#' @param presolve Logical; eliminate proportional columns with
#'   [lp_presolve()] before writing. [read_mps_solution()] restores them.
#'   Defaults to `getOption("multimod.presolve", FALSE)`.
#' @param verbose Logical; report progress.
#' @param stream Logical; build the matrix block by block and write the file
#'   without holding the matrix in memory. The entries are spooled to bucket
#'   files in `<file>.parts/` by column range and merged into the file at the
#'   end; the file is equivalent to the one HiGHS writes. With `presolve =
#'   TRUE` the blocks are built twice, a scan pass that finds the doubleton
#'   rows and an emit pass that applies the substitution. `lp` cannot be
#'   given with `stream = TRUE`.
#' @param buckets Integer; with `stream = TRUE`, the number of bucket files
#'   (one is read back into memory at a time). A streamed build also writes
#'   `<base>_symbols.csv` beside the index tables: the parameters and mappings
#'   it read, with their stored rows and the sum of each parameter's values,
#'   and the rows of each equation and columns of each variable it built.
#' @param substitute Character vector of definition equations to substitute
#'   while the matrix is built (`stream = TRUE` only). A definition is an
#'   equality whose domain is the index set of one of its variables, linear
#'   in the others: its rows are not written, the variable has no columns on
#'   its domain, and every other reference to it there is replaced by the
#'   definition. The definitions are written beside the index tables
#'   (`<base>_subst/`) and [read_mps_solution()] rebuilds the variable from
#'   them. The objective's own definition can be among them (see
#'   [objective_chain()]): the objective is then written on the columns the
#'   definitions resolve to, and its constant part, kept beside the index
#'   tables (`<base>_objective.csv`), is added back by [read_mps_solution()].
#'   A tuple whose definition does not imply the variable's lower bound keeps
#'   its row and column. `<base>_subst/manifest.csv` counts, per definition,
#'   its tuples (`rows`), entries (`nnz`) and the tuples it leaves at zero
#'   (`zero`); with `verbose = TRUE` a definition that is zero on every tuple
#'   of a member of its first index is reported. After the file is written, a sample of each
#'   definition's rows is evaluated from the equation as declared against the
#'   written definitions, and a row that does not hold stops the build and
#'   removes the file (`options(multimod.subst_check = )` sets the sample per
#'   definition, 1000 by default, `0` for none).
#'   Defaults to `getOption("multimod.substitute")`.
#' @param singletons Logical; with `stream = TRUE` and `presolve = TRUE`, a
#'   row left with a single entry is written as a bound on its column and
#'   dropped, and a column the bounds fix at one value is dropped, its entries
#'   moving to the right-hand sides and its cost to the objective's constant
#'   part. [read_mps_solution()] returns such a column at its value and such
#'   a row with its activity; the row's dual is the reduced cost its bound
#'   left on the column. The reduced cost of a column fixed at a value other
#'   than zero is rebuilt from its entries, kept beside the index tables
#'   (`<base>_fixed`); a column fixed at zero has none. A column that the
#'   rows leave one value is fixed the same way, in rows of any length:
#'   every column of a row whose terms can only meet it at their bounds, and
#'   the last free column of a row whose others are fixed. A row all of
#'   whose columns are fixed at values that meet it is dropped. Defaults to
#'   `getOption("multimod.presolve_singletons", FALSE)`.
#' @param aggregate Logical; with `stream = TRUE` and `presolve = TRUE`,
#'   columns whose entries are proportional to each other within a block of
#'   rows are written there on one new column, their weighted sum, which one
#'   new equality row defines. A block is the rows of an equation that share
#'   every index but the last. The capacities of several vintages of one
#'   plant, which enter every hour of a balance with the same profile, are
#'   the case it is meant for. The new columns and rows follow the LP's own in
#'   the file and are listed in `<base>_aggregated`; [read_mps_solution()]
#'   leaves them out, and the values, duals and reduced costs of the LP's own
#'   rows and columns are unchanged. A column's entries in a block are
#'   compared when there are at least `getOption("multimod.aggregate_min",
#'   8L)` of them, and count as proportional within the relative tolerance
#'   `getOption("multimod.aggregate_tol", 1e-12)`. Defaults to
#'   `getOption("multimod.presolve_aggregate", FALSE)`.
#'
#' @return Invisibly, a list of the paths written (`mps`, `col_index`,
#'   `row_index`) and the size of the matrix (`n_rows`, `n_cols`, `nnz`).
#' @export
#' @examples
#' if (requireNamespace("highs", quietly = TRUE)) {
#'   dir <- tempfile("mps-")
#'   dir.create(dir)
#'   mps <- file.path(dir, "toy.mps")
#'   write_mps(example_models$toy, mps, format = "csv")
#'   list.files(dir)
#' }
write_mps <- function(model, file, index_dir = dirname(file), lp = NULL,
                      format = c("parquet", "ipc", "csv"), verbose = FALSE,
                      presolve = getOption("multimod.presolve", FALSE),
                      stream = FALSE, buckets = 64L,
                      substitute = getOption("multimod.substitute"),
                      singletons = getOption("multimod.presolve_singletons", FALSE),
                      aggregate = getOption("multimod.presolve_aggregate", FALSE)) {
  format <- match.arg(format)
  if (isTRUE(stream)) {
    if (!is.null(lp)) stop("write_mps(stream = TRUE) builds the matrix itself; `lp` cannot be given.")
    return(.mx_stream_mps(model, file,
      index_dir = index_dir, format = format,
      buckets = buckets, presolve = isTRUE(presolve),
      verbose = verbose, substitute = substitute,
      singletons = isTRUE(presolve) && isTRUE(singletons),
      aggregate = isTRUE(presolve) && isTRUE(aggregate)
    ))
  }
  if (length(substitute)) stop("write_mps(): `substitute` needs `stream = TRUE`.", call. = FALSE)
  if (!requireNamespace("highs", quietly = TRUE)) {
    stop(
      "write_mps() needs the 'highs' package. Install it with ",
      "install.packages(\"highs\")."
    )
  }
  if (is.null(lp)) lp <- model_to_lp(model, verbose = verbose)
  if (isTRUE(presolve)) lp <- lp_presolve(lp, verbose = verbose)
  t0 <- Sys.time()
  if (verbose) message(format(t0, "[%H:%M:%S] "), "writing MPS ", file)

  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  dir.create(index_dir, recursive = TRUE, showWarnings = FALSE)

  hm <- highs::highs_model(
    L = lp$obj, lower = lp$col_lo, upper = lp$col_up,
    A = lp$A, lhs = lp$row_lo, rhs = lp$row_up,
    maximum = isTRUE(lp$maximum)
  )
  highs::highs_write_model(hm, file)

  paths <- .write_index_tables(
    lp$col_index, lp$row_index, lp$eliminated,
    index_dir, tools::file_path_sans_ext(basename(file)), format
  )

  if (verbose) {
    message(
      format(Sys.time(), "[%H:%M:%S] "), "wrote MPS ", file, " (",
      nrow(lp$row_index), " rows x ", nrow(lp$col_index),
      " cols) plus index tables in ", index_dir, sprintf(
        ", %.0f s",
        as.numeric(difftime(Sys.time(), t0, units = "secs"))
      )
    )
  }
  nnz <- if (methods::is(lp$A, "sparseMatrix")) length(lp$A@x) else sum(lp$A != 0)
  invisible(list(mps = file, col_index = paths$col_index, row_index = paths$row_index,
                 n_rows = as.numeric(nrow(lp$A)), n_cols = as.numeric(ncol(lp$A)),
                 nnz = as.numeric(nnz)))
}

#' Write the index tables beside an MPS file
#' @keywords internal
#' @noRd
.write_index_tables <- function(col_index, row_index, eliminated, index_dir, base, format,
                                keep_subst = FALSE, objective = NULL, fixed = NULL,
                                aggregated = NULL) {
  # the decoder rebuilds substituted variables from this directory; a stale
  # one from an earlier run must not survive a run without substitution
  if (!keep_subst) unlink(file.path(index_dir, paste0(base, "_subst")), recursive = TRUE)
  col_path <- file.path(index_dir, paste0(base, "_col_index"))
  row_path <- file.path(index_dir, paste0(base, "_row_index"))
  # a presolve that eliminated nothing leaves a plain LP: the bundle is
  # written without reduced positions, since an empty table is not stored
  # and the decoder reads `jred` as a promise of one
  if (!is.null(eliminated) && nrow(eliminated) == 0L && !"bcol" %in% names(row_index)) {
    eliminated <- NULL
    drop <- function(x, col) {
      if (col %in% names(x)) {
        x <- data.table::setDT(as.list(x))
        data.table::set(x, j = col, value = NULL)
      }
      x
    }
    col_index <- drop(col_index, "jred")
    row_index <- drop(row_index, "ired")
  }
  # The decoder maps back by POSITION and by the i* columns; the readable
  # `name` column (present only with index_names = TRUE) is dead weight in
  # the bundle and the dominant string allocation — drop it. The rewrap
  # shares the columns: as.data.frame() and `[` would copy the whole table.
  # A table coded with a dictionary keeps its integer codes in the Arrow
  # formats, with the dictionary in `<base>_codes.csv`: plain integers read
  # back in a fraction of the time dictionary columns take. CSV gets the
  # labels.
  codes <- attr(col_index, "codes")
  .index_df <- function(x) {
    keep <- setdiff(names(x), "name")
    df <- data.table::setDT(as.list(x)[keep])
    if (.mx_is_codes(codes) && format == "csv") {
      for (cl in grep("^i[0-9]+$", keep, value = TRUE)) {
        # the codes are the factor's integer codes; no re-matching
        data.table::set(df, j = cl, value = structure(df[[cl]],
          levels = codes$levels,
          class = "factor"
        ))
      }
    }
    # the symbol and type columns take a few values over millions of rows:
    # dictionary-encoded they read back as factors in seconds, where strings
    # would be materialised one by one
    for (cl in intersect(c("symbol", "vtype", "sense"), keep)) {
      if (is.character(df[[cl]])) data.table::set(df, j = cl, value = factor(df[[cl]]))
    }
    data.table::setDF(df)
  }
  # zstd level 3: levels up to 12 give the same size; 15 and above spend
  # tens of seconds per million rows on the sorted member columns
  .save_dataframe(.index_df(col_index), col_path, format = format, compression_level = 3)
  .save_dataframe(.index_df(row_index), row_path, format = format, compression_level = 3)
  # the decoder expands eliminated columns from this table; a stale one from an
  # earlier run with elimination must not survive a run without it
  elim_path <- file.path(index_dir, paste0(base, "_eliminated"))
  unlink(paste0(elim_path, c("", ".parquet", ".arrow", ".feather", ".ipc", ".csv")))
  if (!is.null(eliminated) && nrow(eliminated)) {
    .save_dataframe(data.table::setDF(data.table::copy(eliminated)),
      elim_path,
      format = format
    )
  }
  # the entries of the columns fixed at a nonzero value, from which the
  # decoder rebuilds their reduced costs
  fixed_path <- file.path(index_dir, paste0(base, "_fixed"))
  unlink(paste0(fixed_path, c("", ".parquet", ".arrow", ".feather", ".ipc", ".csv")))
  if (!is.null(fixed) && nrow(fixed)) {
    .save_dataframe(data.table::setDF(data.table::copy(fixed)), fixed_path, format = format)
  }
  # the columns written on a sum: the file then holds one more column and row
  # per group, which the decoder leaves out
  agg_path <- file.path(index_dir, paste0(base, "_aggregated"))
  unlink(paste0(agg_path, c("", ".parquet", ".arrow", ".feather", ".ipc", ".csv")))
  if (!is.null(aggregated) && nrow(aggregated)) {
    .save_dataframe(data.table::setDF(data.table::copy(aggregated)), agg_path, format = format)
  }
  # dim_names rides along inside parquet/Arrow IPC but is lost by CSV, so write it
  # explicitly too - otherwise a csv bundle cannot be mapped back to symbols
  .write_dim_names(attr(col_index, "dim_names"), index_dir, base)
  codes_path <- file.path(index_dir, paste0(base, "_codes.csv"))
  unlink(codes_path)
  if (.mx_is_codes(codes) && format != "csv") .write_codes(codes$levels, codes_path)
  # the objective's symbol, sense and constant part: the solver's value
  # lacks the constant, the decoder adds it
  obj_path <- file.path(index_dir, paste0(base, "_objective.csv"))
  unlink(obj_path)
  if (!is.null(objective)) .write_objective(objective, obj_path)
  list(col_index = col_path, row_index = row_path)
}

#' Build the matrix and write it as MPS without holding it in memory
#'
#' The coefficient blocks are spooled to bucket files by column range as
#' they are built, then merged into the COLUMNS section one bucket at a
#' time; the right-hand side, bounds and index tables come from the index
#' tables and the per-row constants. Peak memory is one block and the index
#' tables. The file is equivalent to the one [write_mps()] writes through
#' HiGHS: positional names, every column present.
#'
#' With `presolve = TRUE` the entries are spooled raw while a scan collects
#' the entry counts and the doubleton rows; `.mx_presolve_map()` composes
#' the substitution, and the sink applies it to the spooled entries bucket
#' by bucket before the file is written (one build, one pass over the
#' spool). The index
#' tables gain `jred` / `ired` and the `eliminated` table is written, as
#' after [lp_presolve()], so [read_mps_solution()] restores the full
#' solution unchanged. Rows the substitution empties are kept (as `0 = 0`
#' rows), where [lp_presolve()] drops them.
#' @keywords internal
#' @noRd
.mx_stream_mps <- function(model, file, index_dir = dirname(file),
                           format = "parquet", buckets = 64L, presolve = FALSE,
                           verbose = FALSE,
                           on_duplicate = c("error", "last", "first"),
                           on_empty_row = c("user_constraints", "all", "warn", "ignore"),
                           chunk_rows = 1000000L, substitute = NULL,
                           singletons = FALSE, aggregate = FALSE) {
  on_duplicate <- match.arg(on_duplicate)
  on_empty_row <- match.arg(on_empty_row)
  t0 <- Sys.time()
  if (verbose) message(format(t0, "[%H:%M:%S] "), "building matrix (streamed)")
  model <- .mx_materialise_formulas(model, verbose = verbose)
  # both index tables coded with the build's dictionary: the members are
  # never held as strings, and the build joins the codes as they are
  codes <- .index_codes(TRUE)
  subst <- .mx_subst_prepare(model, unique(as.character(substitute)), codes)
  subst <- .mx_subst_restrict(model, subst, codes, verbose = verbose)
  col_index <- build_col_index(model,
    verbose = verbose, names = FALSE, codes = codes,
    exclude = .mx_subst_exclude(subst)
  )
  row_index <- build_row_index(model,
    verbose = verbose, names = FALSE, codes = codes,
    skip = .mx_subst_skip(subst)
  )
  base <- tools::file_path_sans_ext(basename(file))
  subst_dir <- file.path(index_dir, paste0(base, "_subst"))
  unlink(subst_dir, recursive = TRUE)
  nrow_lp <- nrow(row_index)
  ncol_lp <- nrow(col_index)
  ztol <- as.numeric(getOption("multimod.zero_tol", 1e-12))

  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  dir.create(index_dir, recursive = TRUE, showWarnings = FALSE)
  parts <- paste0(file, ".parts")
  unlink(parts, recursive = TRUE)
  on.exit(unlink(parts, recursive = TRUE), add = TRUE)

  build <- function(target) {
    build_triplets(model,
      col_index = col_index, row_index = row_index,
      on_duplicate = on_duplicate, verbose = verbose,
      chunk_rows = chunk_rows, sink = target, substitute = subst
    )
  }
  # the definitions evaluated over their domains, for the decode
  symbols <- NULL
  export <- function(tr) {
    symbols <<- attr(tr, "symbols")
    if (!length(subst)) {
      return(invisible())
    }
    on.exit(symbols <<- .mx_symbols_read(attr(tr, "ctx")), add = TRUE)
    if (verbose) message(format(Sys.time(), "[%H:%M:%S] "), "writing the substituted definitions")
    .mx_subst_export(attr(tr, "ctx"), as.numeric(col_index$lo), subst_dir, format, ztol,
      verbose = verbose
    )
  }
  rhs_of <- function(tr) {
    rhs <- rep(0, nrow_lp)
    if (nrow(tr$rhs)) rhs[tr$rhs$i] <- tr$rhs$rhs
    rhs[abs(rhs) < ztol] <- 0
    rhs
  }
  # Everything the writer needs stays at full-index length and is passed
  # as it is: the sense as a small code, the right-hand side, the objective
  # sparse, the column bounds straight from the index table. The writer
  # applies the zero tolerance and, with a map, the reduction itself.
  sense_code <- match(row_index$sense, c("==", "<=", ">=")) - 1L
  if (anyNA(sense_code)) {
    stop("write_mps: unknown relation(s): ",
      paste(unique(row_index$sense[is.na(sense_code)]), collapse = ", "),
      call. = FALSE
    )
  }
  # the objective: an indicator on the declared variable's column or, when
  # that variable is substituted, its definition evaluated once over the
  # remaining columns, the constant part being the objective's offset
  obj_sym <- .lp_objective_symbol(model)
  flattened <- obj_sym$symbol %in% names(subst)
  obj_spec <- if (flattened) NULL else .lp_objective(model, col_index)
  objective_of <- function(tr) {
    if (!flattened) {
      return(list(j = as.integer(obj_spec$j), x = rep(1, length(obj_spec$j)), offset = 0))
    }
    ctx <- attr(tr, "ctx")
    ev <- .mx_subst_eval(obj_sym$symbol, ctx, .mx_subst_def(obj_sym$symbol, ctx))
    tt <- ev$tt[, list(coef = sum(coef)), by = "j"]
    tt <- tt[abs(tt$coef) >= ztol]
    list(j = as.integer(tt$j), x = as.numeric(tt$coef), offset = sum(ev$cc$value))
  }
  eliminated <- NULL
  rowbounds <- NULL
  map <- NULL
  shift <- NULL
  fixed <- NULL
  aggregated <- NULL

  if (isTRUE(presolve)) {
    # one build: the entries are spooled raw to the sink while the scan
    # collects the counts and the doubleton rows; the substitution is then
    # applied to the spooled entries bucket by bucket
    if (verbose) message(format(Sys.time(), "[%H:%M:%S] "), "building matrix (streamed), scanning for the presolve")
    track <- as.integer(getOption("multimod.presolve_track", 4L))
    sink <- mm_sink_open(parts, as.integer(buckets), nrow_lp, ncol_lp)
    # only an equality row can be substituted away: the others just count,
    # or with `singletons` are kept while short, to become a bound when a
    # single entry is left
    tracked <- if (isTRUE(singletons)) ifelse(sense_code == 0L, 1L, 2L) else sense_code == 0L
    scan <- structure(mm_scan_open(nrow_lp, ncol_lp, track, tracked, .mx_threads()),
      class = "mm_scan"
    )
    rm(tracked)
    mm_scan_attach(scan, sink)
    tr <- build(scan)
    mm_sink_close(sink)
    export(tr)
    ob <- objective_of(tr)
    rhs <- rhs_of(tr)
    rm(tr)
    gc(FALSE)
    .report_empty_rows(which(mm_scan_counts(scan)$row_counts == 0L), row_index, on_empty_row)
    vt <- if ("vtype" %in% names(col_index)) col_index[["vtype"]] else NULL
    lo_use <- col_index$lo
    up_use <- col_index$up
    met <- NULL
    if (isTRUE(singletons)) {
      # columns the rows leave one value, in rows of any length
      if (verbose) message(format(Sys.time(), "[%H:%M:%S] "), "fixing the columns the rows determine")
      pr <- mm_propagate(
        sink, sense_code, as.double(rhs), as.double(lo_use), as.double(up_use),
        .mx_int_cols(vt, ncol_lp),
        as.integer(getOption("multimod.propagate_passes", 10L)), ztol
      )
      if (pr$crossing > 0) {
        warning("presolve: ", pr$crossing, " column(s) have an interval that a row contradicts; ",
          "the LP may be infeasible.", call. = FALSE)
      }
      if (verbose) {
        message(sprintf("  %.0f columns fixed in %d pass(es), %d rows met by fixed columns",
                        pr$fixed, pr$passes, sum(pr$met)))
      }
      lo_use <- pr$lo
      up_use <- pr$up
      if (any(pr$met)) met <- pr$met
      rm(pr)
    }
    if (verbose) message(format(Sys.time(), "[%H:%M:%S] "), "composing the substitution")
    pm <- .mx_presolve_map(scan, row_index$sense, rhs, lo_use, up_use, vt,
      tol = ztol, verbose = verbose, singletons = singletons, met = met
    )
    rm(scan, met)
    gc(FALSE)
    map <- pm$map
    eliminated <- pm$eliminated
    rowbounds <- pm$rowbounds
    rm(pm)
    if (verbose) message(format(Sys.time(), "[%H:%M:%S] "), "applying the substitution to the spooled entries")
    # the buckets of the reduced LP are cut at equal entry counts
    mm_sink_remap(sink, map, ztol)
    # what the columns fixed at a value moved out of the matrix: a shift of
    # the right-hand sides, their entries for the decode, and a constant in
    # the objective
    fx <- mm_sink_fixed(sink, as.double(rhs), ztol)
    shift <- fx$shift
    if (verbose && fx$settled > 0) {
      message(format(Sys.time(), "[%H:%M:%S] "), fx$settled,
              " right-hand side(s) left by fixed columns were rounding and are zero")
    }
    if (length(fx$row)) fixed <- data.table::data.table(row = fx$row, col = fx$col, coef = fx$x)
    rm(fx)
    if (length(ob$j)) {
      rs <- mm_map_resolve(map, as.integer(ob$j))
      ob$offset <- ob$offset + sum(ob$x * rs$value)
      k <- which(rs$root > 0L)
      if (length(k)) {
        # the objective is row 0 of the table
        fixed <- rbind(fixed, data.table::data.table(row = 0L, col = rs$root[k], coef = ob$x[k] * rs$mult[k]))
      }
    }
    nrow_out <- sum(!is.na(mm_map_positions(map, "row")))
    ncol_out <- sum(!is.na(mm_map_positions(map, "col")))
    if (isTRUE(aggregate)) {
      if (verbose) message(format(Sys.time(), "[%H:%M:%S] "), "writing proportional columns on their sums")
      ag <- mm_sink_aggregate(
        sink, .mx_row_blocks(row_index, mm_map_positions(map, "row")),
        as.integer(getOption("multimod.aggregate_min", 8L)),
        as.numeric(getOption("multimod.aggregate_tol", 1e-12))
      )
      if (ag$groups > 0) {
        # the members by their column of the full index
        kept <- which(!is.na(mm_map_positions(map, "col")))
        aggregated <- data.table::data.table(group = ag$group, col = kept[ag$col], factor = ag$factor)
        rm(kept)
        nrow_out <- nrow_out + ag$groups
        ncol_out <- ncol_out + ag$groups
      }
      if (verbose) {
        message(sprintf(
          "  %d groups of %d columns, %.0f entries fewer", as.integer(ag$groups), length(ag$col), ag$removed
        ))
      }
      rm(ag)
    }
  } else {
    sink <- mm_sink_open(parts, as.integer(buckets), nrow_lp, ncol_lp)
    tr <- build(sink)
    closed <- mm_sink_close(sink)
    export(tr)
    ob <- objective_of(tr)
    rhs <- rhs_of(tr)
    rm(tr)
    gc(FALSE)
    .report_empty_rows(which(closed$row_counts == 0L), row_index, on_empty_row)
    nrow_out <- nrow_lp
    ncol_out <- ncol_lp
  }
  row_index <- data.table::setDT(as.list(row_index))
  data.table::set(row_index, j = "rhs", value = rhs)
  if (!is.null(shift)) data.table::set(row_index, j = "shift", value = shift)
  if (!is.null(map)) {
    col_index <- data.table::setDT(as.list(col_index))
    data.table::set(col_index, j = "jred", value = mm_map_positions(map, "col"))
    data.table::set(row_index, j = "ired", value = mm_map_positions(map, "row"))
    if (NROW(rowbounds)) {
      # a row written as a bound keeps its column and its entry, from which
      # the decoder gives the row its activity
      bcol <- rep(NA_integer_, nrow_lp)
      bcoef <- rep(NA_real_, nrow_lp)
      bcol[rowbounds$row] <- rowbounds$col
      bcoef[rowbounds$row] <- rowbounds$coef
      data.table::set(row_index, j = "bcol", value = bcol)
      data.table::set(row_index, j = "bcoef", value = bcoef)
      rm(bcol, bcoef)
    }
  }

  if (verbose) message(format(Sys.time(), "[%H:%M:%S] "), "writing MPS ", file)
  nnz <- mm_mps_write(
    file, sink, map, sense_code, rhs, ob$j, ob$x,
    as.numeric(col_index$lo), as.numeric(col_index$up),
    isTRUE(obj_sym$maximum), ztol
  )
  rm(sink, map)
  gc(FALSE)
  paths <- .write_index_tables(col_index, row_index, eliminated, index_dir,
    base, format,
    keep_subst = length(subst) > 0,
    objective = list(
      symbol = obj_sym$symbol,
      sense = if (obj_sym$maximum) "max" else "min",
      offset = ob$offset, flattened = flattened
    ),
    fixed = fixed, aggregated = aggregated
  )
  # what the build read, for telling two matrices of one scenario apart
  if (!is.null(symbols)) {
    # with the rows of each equation and the columns of each variable, as
    # built (before the presolve)
    counted <- function(kind, sym) {
      n <- table(as.character(sym))
      data.frame(
        kind = rep(kind, length(n)), name = names(n), rows = as.numeric(n),
        sum = rep(NA_real_, length(n)), stringsAsFactors = FALSE
      )
    }
    symbols <- rbind(symbols, counted("equation", row_index$symbol), counted("variable", col_index$symbol))
    utils::write.csv(symbols, file.path(index_dir, paste0(base, "_symbols.csv")), row.names = FALSE)
  }
  n_check <- as.integer(getOption("multimod.subst_check", 1000L))
  if (length(subst) && n_check > 0L) {
    if (verbose) message(format(Sys.time(), "[%H:%M:%S] "), "checking the substituted definitions")
    tryCatch(
      .mx_subst_check(model, subst, codes, col_index, subst_dir, format,
        n = n_check, on_duplicate = on_duplicate, verbose = verbose
      ),
      error = function(e) {
        # a matrix whose definitions do not hold must not be solved
        unlink(file)
        stop(e)
      }
    )
  }
  if (verbose) {
    message(
      format(Sys.time(), "[%H:%M:%S] "), "wrote MPS ", file, " (",
      nrow_out, " rows x ", ncol_out, " cols, ", nnz, " nonzeros",
      if (!is.null(eliminated)) sprintf(", %d columns eliminated", nrow(eliminated)) else "",
      ") plus index tables in ", index_dir,
      sprintf(", %.0f s", as.numeric(difftime(Sys.time(), t0, units = "secs")))
    )
  }
  invisible(list(mps = file, col_index = paths$col_index, row_index = paths$row_index,
                 n_rows = as.numeric(nrow_out), n_cols = as.numeric(ncol_out),
                 nnz = as.numeric(nnz)))
}
