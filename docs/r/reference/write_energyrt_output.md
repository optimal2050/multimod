# Write a solution in energyRt's `output/` layout

Reproduces what energyRt's generated `output.py` writes, so
[`energyRt::read_solution()`](https://energyRt.org/reference/read.html)
consumes it unchanged: the per-variable tables of
[`write_solution()`](https://optimal2050.github.io/multimod/r/reference/write_solution.md),
plus a `variable_list.csv` naming what was written, a set-membership
table and a run log.

## Usage

``` r
write_energyrt_output(
  solution,
  dir,
  format = c("arrow", "csv", "parquet"),
  variables = NULL,
  duals = NULL,
  constraint_dims = NULL
)
```

## Arguments

- solution:

  The list returned by
  [`read_mps_solution()`](https://optimal2050.github.io/multimod/r/reference/read_mps_solution.md)
  or
  [`solve_highs()`](https://optimal2050.github.io/multimod/r/reference/solve_highs.md).

- dir:

  Output directory; created if absent.

- format:

  `"arrow"` (Arrow IPC, lz4 - what energyRt writes), `"csv"` or
  `"parquet"`.

- variables:

  Optional character vector limiting which variables to write.

- duals:

  `NULL` or `FALSE` (default) writes none. `TRUE` writes, under `duals/`
  in `dir`, the dual of every constraint and the reduced cost of every
  variable the solution carries; a character vector names the
  constraints, and reduced costs are written with them. Rows with a zero
  or missing dual are left out; `dual_list.csv` lists what was written
  and how many rows of each symbol had none.

- constraint_dims:

  Optional named list, by constraint, of its index column names in index
  order, used where the row index carries none.

## Value

Invisibly, the paths written.

## See also

[`write_solution()`](https://optimal2050.github.io/multimod/r/reference/write_solution.md)
