# The parts of a typeset equation

Renders an equation to LaTeX and returns its pieces separately – header
fields, the body, the definitions of lifted conditions – with no page
layout around them.
[`as_latex()`](https://optimal2050.github.io/multimod/r/reference/as_latex.md)
gives the same equation as one block for a LaTeX document; this form is
for placing the math elsewhere (a web page, a slide, another typesetting
system).

## Usage

``` r
equation_latex(
  x,
  model = NULL,
  maps = c("where", "drop", "inline"),
  max_len = 100,
  ...
)
```

## Arguments

- x:

  An `mm_equation`.

- model:

  The model the equation belongs to; supplies the short index names
  (`model$index_aliases`). `NULL` to use set names.

- maps:

  What happens to the conditions inside the body (the maps and
  comparisons that restrict a term or a sum). `"where"` replaces each by
  a placeholder \\\psi_i\\ and returns its definition in `where`;
  `"drop"` removes them, leaving the bare structure of the equation;
  `"inline"` leaves them in place.

- max_len:

  Approximate line length at which the body is broken.

- ...:

  Passed to
  [`as_latex()`](https://optimal2050.github.io/multimod/r/reference/as_latex.md)
  for the nested nodes.

## Value

A list of LaTeX strings: `name`, `desc` (plain text), `index` (the
equation's indices, `""` for a scalar), `domain` (the map the equation
is declared over, or `NULL`), `relation`, `body` (the rows of an
`aligned` environment, joined by newlines) and `where` (a named
character vector, placeholder to definition; empty unless
`maps = "where"`). The equation's own domain is reported in every mode.

## See also

[`as_latex()`](https://optimal2050.github.io/multimod/r/reference/as_latex.md),
[`write_latex()`](https://optimal2050.github.io/multimod/r/reference/write_latex.md),
[`remap_ast_elements()`](https://optimal2050.github.io/multimod/r/reference/remap_ast_elements.md).

## Examples

``` r
eq <- example_models$toy$equations$eqCapLim
parts <- equation_latex(eq, model = example_models$toy)
cat(parts$body)
#> &\bm{\mathit{vGen}}_{\texttt{h},\texttt{r}} \le \mathsf{pAvail}_{\texttt{h},\texttt{r}}  \cdot  \bm{\mathit{vCap}}_{\texttt{h},\texttt{r}} \\
```
