# The non-zeros of an LP matrix, or of a part of it

One row per non-zero coefficient of the constraint matrix, with the
equation and the variable it belongs to and their set elements. The
selection arguments are those of
[`gg_lp()`](https://optimal2050.github.io/multimod/r/reference/gg_lp.md),
which plots this table.

## Usage

``` r
lp_cells(
  object,
  equations = NULL,
  variables = NULL,
  where = NULL,
  rows = NULL,
  cols = NULL,
  where_strict = FALSE,
  order = c("declared", "nnz", "set"),
  order_by = NULL,
  drop_empty = NULL,
  sets = TRUE,
  ...
)
```

## Arguments

- object:

  An LP from
  [`model_to_lp()`](https://optimal2050.github.io/multimod/r/reference/model_to_lp.md)
  (also after
  [`lp_presolve()`](https://optimal2050.github.io/multimod/r/reference/lp_presolve.md)),
  or a model, from which the LP is built.

- equations, variables:

  Names of the equations (rows) and variables (columns) to keep. A
  single string that is not a name is used as a regular expression.

- where:

  A named list `set = elements`: only rows and columns indexed by those
  elements are kept, for example `list(region = "R1")`.

- rows, cols:

  Positions in the full matrix; two increasing numbers are a range,
  `c(from, to)`.

- where_strict:

  What happens to an equation or variable that is not indexed by a set
  named in `where`: kept (`FALSE`, the default) or dropped.

- order:

  The order of rows and columns: as `"declared"`; families of equations
  and variables by their number of non-zeros (`"nnz"`); or, inside each
  family, by the elements of the set named in `order_by` (`"set"`).

- order_by:

  A set name, for `order = "set"`.

- drop_empty:

  Drop the rows and columns of the selection that hold no non-zero.
  `NULL` (default) drops them when `equations`, `variables` or `where`
  narrows the matrix, and keeps them otherwise.

- sets:

  If `TRUE` (default), the set elements of each row and column are added
  as columns `eq.<set>` and `var.<set>`.

- ...:

  Passed to
  [`model_to_lp()`](https://optimal2050.github.io/multimod/r/reference/model_to_lp.md)
  when `object` is a model.

## Value

A `data.table` with `row` and `col` (positions in the selection, in
drawing order), `i` and `j` (positions in the full matrix), `value`,
`equation`, `variable`, and the set columns. The attributes `nrow`,
`ncol` and `full` give the size of the selection and of the matrix.

## Examples

``` r
lp <- model_to_lp(example_models$toy)
lp_cells(lp)
#>       row   col     i     j   value equation variable eq.tech eq.region
#>     <int> <int> <int> <int>   <num>   <char>   <char>  <char>    <char>
#>  1:     1     1     1     1   -0.85 eqCapLim     vCap    coal     north
#>  2:     9     1     9     1 -120.00   eqCost     vCap    <NA>      <NA>
#>  3:     2     2     2     2   -0.85 eqCapLim     vCap     gas     north
#>  4:     9     2     9     2  -70.00   eqCost     vCap    <NA>      <NA>
#>  5:     3     3     3     3   -0.90 eqCapLim     vCap    wind     north
#>  6:     9     3     9     3  -90.00   eqCost     vCap    <NA>      <NA>
#>  7:     4     4     4     4   -0.90 eqCapLim     vCap    coal     south
#>  8:     9     4     9     4 -120.00   eqCost     vCap    <NA>      <NA>
#>  9:     5     5     5     5   -0.35 eqCapLim     vCap     gas     south
#> 10:     9     5     9     5  -70.00   eqCost     vCap    <NA>      <NA>
#> 11:     6     6     6     6   -0.25 eqCapLim     vCap    wind     south
#> 12:     9     6     9     6  -90.00   eqCost     vCap    <NA>      <NA>
#> 13:     1     7     1     7    1.00 eqCapLim     vGen    coal     north
#> 14:     7     7     7     7    1.00 eqDemand     vGen    <NA>     north
#> 15:     9     7     9     7  -30.00   eqCost     vGen    <NA>      <NA>
#> 16:     2     8     2     8    1.00 eqCapLim     vGen     gas     north
#> 17:     7     8     7     8    1.00 eqDemand     vGen    <NA>     north
#> 18:     9     8     9     8  -55.00   eqCost     vGen    <NA>      <NA>
#> 19:     3     9     3     9    1.00 eqCapLim     vGen    wind     north
#> 20:     7     9     7     9    1.00 eqDemand     vGen    <NA>     north
#> 21:     4    10     4    10    1.00 eqCapLim     vGen    coal     south
#> 22:     8    10     8    10    1.00 eqDemand     vGen    <NA>     south
#> 23:     9    10     9    10  -30.00   eqCost     vGen    <NA>      <NA>
#> 24:     5    11     5    11    1.00 eqCapLim     vGen     gas     south
#> 25:     8    11     8    11    1.00 eqDemand     vGen    <NA>     south
#> 26:     9    11     9    11  -55.00   eqCost     vGen    <NA>      <NA>
#> 27:     6    12     6    12    1.00 eqCapLim     vGen    wind     south
#> 28:     8    12     8    12    1.00 eqDemand     vGen    <NA>     south
#> 29:     9    13     9    13    1.00   eqCost    vCost    <NA>      <NA>
#>       row   col     i     j   value equation variable eq.tech eq.region
#>     <int> <int> <int> <int>   <num>   <char>   <char>  <char>    <char>
#>     var.tech var.region
#>       <char>     <char>
#>  1:     coal      north
#>  2:     coal      north
#>  3:      gas      north
#>  4:      gas      north
#>  5:     wind      north
#>  6:     wind      north
#>  7:     coal      south
#>  8:     coal      south
#>  9:      gas      south
#> 10:      gas      south
#> 11:     wind      south
#> 12:     wind      south
#> 13:     coal      north
#> 14:     coal      north
#> 15:     coal      north
#> 16:      gas      north
#> 17:      gas      north
#> 18:      gas      north
#> 19:     wind      north
#> 20:     wind      north
#> 21:     coal      south
#> 22:     coal      south
#> 23:     coal      south
#> 24:      gas      south
#> 25:      gas      south
#> 26:      gas      south
#> 27:     wind      south
#> 28:     wind      south
#> 29:     <NA>       <NA>
#>     var.tech var.region
#>       <char>     <char>
lp_cells(lp, equations = "eqCapLim", where = list(region = "north"))
#>      row   col     i     j value equation variable eq.tech eq.region var.tech
#>    <int> <int> <int> <int> <num>   <char>   <char>  <char>    <char>   <char>
#> 1:     1     1     1     1 -0.85 eqCapLim     vCap    coal     north     coal
#> 2:     2     2     2     2 -0.85 eqCapLim     vCap     gas     north      gas
#> 3:     3     3     3     3 -0.90 eqCapLim     vCap    wind     north     wind
#> 4:     1     4     1     7  1.00 eqCapLim     vGen    coal     north     coal
#> 5:     2     5     2     8  1.00 eqCapLim     vGen     gas     north      gas
#> 6:     3     6     3     9  1.00 eqCapLim     vGen    wind     north     wind
#>    var.region
#>        <char>
#> 1:      north
#> 2:      north
#> 3:      north
#> 4:      north
#> 5:      north
#> 6:      north
```
