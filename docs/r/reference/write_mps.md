# Write a model to MPS, with the index tables needed to read results back

HiGHS writes MPS quickly precisely because it does not carry symbolic
names: the file uses positional ones (`c0`, `r0`, ...). The row and
column index tables written alongside carry the mapping back to
`(symbol, index tuple)`, so a solution vector returned by a remote
solver can be interpreted.

## Usage

``` r
write_mps(
  model,
  file,
  index_dir = dirname(file),
  lp = NULL,
  format = c("parquet", "ipc", "csv"),
  verbose = FALSE,
  presolve = getOption("multimod.presolve", FALSE),
  stream = FALSE,
  buckets = 64L,
  substitute = getOption("multimod.substitute"),
  singletons = getOption("multimod.presolve_singletons", FALSE),
  aggregate = getOption("multimod.presolve_aggregate", FALSE)
)
```

## Arguments

- model:

  A multimod model with data attached.

- file:

  Path of the `.mps` file to write.

- index_dir:

  Directory for the index tables; defaults to the directory of `file`.

- lp:

  Optional pre-built LP from
  [`model_to_lp()`](https://optimal2050.github.io/multimod/r/reference/model_to_lp.md).

- format:

  Storage format for the index tables, passed to the package's
  [`.save_dataframe()`](https://optimal2050.github.io/multimod/r/reference/dot-save_dataframe.md):
  `"parquet"` (default; zstd level 3), `"ipc"` or `"csv"`.

- verbose:

  Logical; report progress.

- presolve:

  Logical; eliminate proportional columns with
  [`lp_presolve()`](https://optimal2050.github.io/multimod/r/reference/lp_presolve.md)
  before writing.
  [`read_mps_solution()`](https://optimal2050.github.io/multimod/r/reference/read_mps_solution.md)
  restores them. Defaults to `getOption("multimod.presolve", FALSE)`.

- stream:

  Logical; build the matrix block by block and write the file without
  holding the matrix in memory. The entries are spooled to bucket files
  in `<file>.parts/` by column range and merged into the file at the
  end; the file is equivalent to the one HiGHS writes. With
  `presolve = TRUE` the blocks are built twice, a scan pass that finds
  the doubleton rows and an emit pass that applies the substitution.
  `lp` cannot be given with `stream = TRUE`.

- buckets:

  Integer; with `stream = TRUE`, the number of bucket files (one is read
  back into memory at a time). A streamed build also writes
  `<base>_symbols.csv` beside the index tables: the parameters and
  mappings it read, with their stored rows and the sum of each
  parameter's values, and the rows of each equation and columns of each
  variable it built.

- substitute:

  Character vector of definition equations to substitute while the
  matrix is built (`stream = TRUE` only). A definition is an equality
  whose domain is the index set of one of its variables, linear in the
  others: its rows are not written, the variable has no columns on its
  domain, and every other reference to it there is replaced by the
  definition. The definitions are written beside the index tables
  (`<base>_subst/`) and
  [`read_mps_solution()`](https://optimal2050.github.io/multimod/r/reference/read_mps_solution.md)
  rebuilds the variable from them. The objective's own definition can be
  among them (see
  [`objective_chain()`](https://optimal2050.github.io/multimod/r/reference/objective_chain.md)):
  the objective is then written on the columns the definitions resolve
  to, and its constant part, kept beside the index tables
  (`<base>_objective.csv`), is added back by
  [`read_mps_solution()`](https://optimal2050.github.io/multimod/r/reference/read_mps_solution.md).
  A tuple whose definition does not imply the variable's lower bound
  keeps its row and column. `<base>_subst/manifest.csv` counts, per
  definition, its tuples (`rows`), entries (`nnz`) and the tuples it
  leaves at zero (`zero`); with `verbose = TRUE` a definition that is
  zero on every tuple of a member of its first index is reported. After
  the file is written, a sample of each definition's rows is evaluated
  from the equation as declared against the written definitions, and a
  row that does not hold stops the build and removes the file
  (`options(multimod.subst_check = )` sets the sample per definition,
  1000 by default, `0` for none). Defaults to
  `getOption("multimod.substitute")`.

- singletons:

  Logical; with `stream = TRUE` and `presolve = TRUE`, a row left with a
  single entry is written as a bound on its column and dropped, and a
  column the bounds fix at one value is dropped, its entries moving to
  the right-hand sides and its cost to the objective's constant part.
  [`read_mps_solution()`](https://optimal2050.github.io/multimod/r/reference/read_mps_solution.md)
  returns such a column at its value and such a row with its activity;
  the row's dual is the reduced cost its bound left on the column. The
  reduced cost of a column fixed at a value other than zero is rebuilt
  from its entries, kept beside the index tables (`<base>_fixed`); a
  column fixed at zero has none. A column that the rows leave one value
  is fixed the same way, in rows of any length: every column of a row
  whose terms can only meet it at their bounds, and the last free column
  of a row whose others are fixed. A row all of whose columns are fixed
  at values that meet it is dropped. Defaults to
  `getOption("multimod.presolve_singletons", FALSE)`.

- aggregate:

  Logical; with `stream = TRUE` and `presolve = TRUE`, columns whose
  entries are proportional to each other within a block of rows are
  written there on one new column, their weighted sum, which one new
  equality row defines. A block is the rows of an equation that share
  every index but the last. The capacities of several vintages of one
  plant, which enter every hour of a balance with the same profile, are
  the case it is meant for. The new columns and rows follow the LP's own
  in the file and are listed in `<base>_aggregated`;
  [`read_mps_solution()`](https://optimal2050.github.io/multimod/r/reference/read_mps_solution.md)
  leaves them out, and the values, duals and reduced costs of the LP's
  own rows and columns are unchanged. A column's entries in a block are
  compared when there are at least
  `getOption("multimod.aggregate_min", 8L)` of them, and count as
  proportional within the relative tolerance
  `getOption("multimod.aggregate_tol", 1e-12)`. Defaults to
  `getOption("multimod.presolve_aggregate", FALSE)`.

## Value

Invisibly, a list of the paths written (`mps`, `col_index`, `row_index`)
and the size of the matrix (`n_rows`, `n_cols`, `nnz`).

## Details

**The `.mps` and its index files must travel together** - the file alone
cannot be mapped back to model symbols.

## Examples

``` r
if (requireNamespace("highs", quietly = TRUE)) {
  dir <- tempfile("mps-")
  dir.create(dir)
  mps <- file.path(dir, "toy.mps")
  write_mps(example_models$toy, mps, format = "csv")
  list.files(dir)
}
#> WARNING: Column names are not present, or contain duplicates: using names with prefix "c", beginning with suffix 0
#> WARNING: Row    names are not present, or contain duplicates: using names with prefix "r", beginning with suffix 0
#> Writing the model to C:\Users\admin\AppData\Local\Temp\RtmpuKWWsu\mps-ff6c4fd443d7/toy.mps
#> [1] "toy.mps"           "toy_col_index.csv" "toy_dim_names.csv"
#> [4] "toy_row_index.csv"
```
