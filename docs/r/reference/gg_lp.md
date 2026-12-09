# Plot the LP matrix

Draws the constraint matrix of a model: every non-zero coefficient at
its row (equation) and column (variable). The whole matrix or a part of
it can be drawn: the selection arguments narrow it by equation, by
variable, by the elements of a set or by position, and a new call with a
narrower selection is a zoom. A matrix too large to draw cell by cell is
binned to a grid.

## Usage

``` r
gg_lp(
  object,
  type = c("cells"),
  equations = NULL,
  variables = NULL,
  where = NULL,
  rows = NULL,
  cols = NULL,
  where_strict = FALSE,
  colour = c("magnitude", "sign", "equation", "variable", "none"),
  order = c("declared", "nnz", "set"),
  order_by = NULL,
  bins = NULL,
  max_cells = 2e+05,
  labels = TRUE,
  drop_empty = NULL,
  ...
)

# S3 method for class 'mm_lp'
plot(x, ...)

# S3 method for class 'mm_lp'
autoplot(object, ...)
```

## Arguments

- object:

  An LP from
  [`model_to_lp()`](https://optimal2050.github.io/multimod/r/reference/model_to_lp.md)
  (also after
  [`lp_presolve()`](https://optimal2050.github.io/multimod/r/reference/lp_presolve.md)),
  or a model, from which the LP is built.

- type:

  `"cells"`: one mark per non-zero.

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

- colour:

  What the fill shows: the `"magnitude"` of the coefficient (the decade
  of its absolute value), its `"sign"`, the `"equation"` or the
  `"variable"` it belongs to, or `"none"`.

- order:

  The order of rows and columns: as `"declared"`; families of equations
  and variables by their number of non-zeros (`"nnz"`); or, inside each
  family, by the elements of the set named in `order_by` (`"set"`).

- order_by:

  A set name, for `order = "set"`.

- bins:

  The number of tiles along the longer side when the matrix is binned.
  `NULL` bins only a selection with more than `max_cells` non-zeros, to
  300 tiles.

- max_cells:

  The number of non-zeros past which the matrix is binned.

- labels:

  If `TRUE`, the axes name the equation and variable families and thin
  lines separate them.

- drop_empty:

  Drop the rows and columns of the selection that hold no non-zero.
  `NULL` (default) drops them when `equations`, `variables` or `where`
  narrows the matrix, and keeps them otherwise.

- ...:

  Passed to
  [`model_to_lp()`](https://optimal2050.github.io/multimod/r/reference/model_to_lp.md)
  when `object` is a model.

- x:

  An LP from
  [`model_to_lp()`](https://optimal2050.github.io/multimod/r/reference/model_to_lp.md).

## Value

A `ggplot` object.

## Details

`gg_lp()` builds the figure; `autoplot()` returns the same figure and
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) draws it.
[`lp_cells()`](https://optimal2050.github.io/multimod/r/reference/lp_cells.md)
returns the table behind it.

## Examples

``` r
lp <- model_to_lp(example_models$toy)
if (requireNamespace("ggplot2", quietly = TRUE)) {
  gg_lp(lp)
  gg_lp(lp, equations = "eqCapLim", where = list(region = "north"),
        colour = "sign")
}
```
