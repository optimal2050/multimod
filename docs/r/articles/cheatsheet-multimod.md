# Cheat sheet: Models across languages

One linear model as an abstract syntax tree (AST): declared in R or read
from GAMS and MathProg, rendered to MathProg, JuMP, Pyomo, GAMS and
LaTeX, solved from its matrix with HiGHS or cuOpt, or through generated
code

[PDF, A4, 2
pages](https://optimal2050.github.io/multimod/r/cheatsheets/multimod-cheatsheet.pdf)
· multimod 0.6.0.9000 (dev) · 2026-11-29

Declare sets, mappings, data

``` r
library(multimod)
tc <- c("coal", "wind")
rg <- c("N", "S")
m <- new_model(name = "mini",
  sets = list(
    tech = new_set("tech", data = tc),
    region = new_set("region", data = rg)),
  mappings = list(
    mT = new_mapping("mT", dims = "tech",
      data = data.frame(tech = tc)),
    mR = new_mapping("mR", dims = "region",
      data = data.frame(region = rg))),
  parameters = list(
    pCost = new_parameter("pCost", dims = "tech",
      data = data.frame(tech = tc, value = c(3, 1))),
    pMax = new_parameter("pMax", dims = "tech",
      data = data.frame(tech = tc, value = c(20, 6))),
    pDem = new_parameter("pDem", dims = "region",
      data = data.frame(region = rg,
                        value = c(10, 5)))))
```

Declarations say what exists, data how much of it. Mappings are the
*domains* of variables and equations: a tuple absent from the mapping
has no row or column.

Variables, equations, objective

``` r
m$variables <- list(
  vGen = new_variable("vGen", vtype = "positive",
    dims = c("tech", "region")),
  vCost = new_variable("vCost", dims = character(0)))
m$equations$eqDem <- mm_equation(m,
  "eqDem{region in mR}:
   sum{t in tech} vGen[t,region] >= pDem[region]")
m$equations$eqMax <- mm_equation(m,
  "eqMax{tech in mT}:
   sum{r in region} vGen[tech,r] <= pMax[tech]")
m$equations$eqCost <- mm_equation(m,
  "eqCost: vCost =
   sum{t in tech, r in region} pCost[t] * vGen[t,r]")
m$objectives <- list(list(equation = "eqCost",
  variable = "vCost", sense = "minimize"))
m <- add_index_aliases(m)
```

`vGen` has no `domain`: it spans the product of its sets. The objective
is the equation that defines `vCost`. Domain iterators carry the set
names (`{tech in mT}`).

Solve, render

``` r
r <- solve_highs(m, attach = FALSE)
r$primal[, c("symbol", "i1", "i2", "value")]
```

``` out
   symbol     i1     i2 value
   <char> <char> <char> <num>
1:   vGen   coal      N     9
2:   vGen   coal      S     0
3:   vGen   wind      N     1
4:   vGen   wind      S     5
5:  vCost   <NA>   <NA>    33
```

``` r
eq <- m$equations$eqMax
cat(as_gmpl(eq, model = m))
```

``` out
s.t. eqMax{h in mT}: sum{r in region} vGen[h,r] <= pMax[h];
```

``` r
cat(as_jump(eq, model = m))
```

``` out
@constraint(
    model,
    eqMax[(h) in mT],
    sum(vGen[h, r] for r in region) <= get(pMax, h, pMaxDef)
)
```

Anatomy of a model

|  |  |
|----|----|
| `$sets` | [`new_set()`](https://optimal2050.github.io/multimod/r/reference/new_set.html): the members of a dimension |
| `$mappings` | [`new_mapping()`](https://optimal2050.github.io/multimod/r/reference/new_mapping.html): tuples over sets |
| `$parameters` | [`new_parameter()`](https://optimal2050.github.io/multimod/r/reference/new_parameter.html): dimension columns + `value` |
| `$variables` | [`new_variable()`](https://optimal2050.github.io/multimod/r/reference/new_variable.html): dims, domain, `vtype`, `bounds` |
| `$equations` | [`new_equation()`](https://optimal2050.github.io/multimod/r/reference/new_equation.html) or [`mm_equation()`](https://optimal2050.github.io/multimod/r/reference/mm_equation.html) |
| `$objectives` | list of `equation`, `variable`, `sense` |
| `$index_aliases` | short iterators for generated code |

Each part is a small S3 object; every constructor checks its node
against the schema as it is built. Two models ship with the package,
used below:

``` r
toy <- example_models$toy
big <- example_models$energyRt$multimod
```

`toy`: three technologies, two regions; `big`: an energy system model
read from GAMS, with data.

Declarations

[`new_set`](https://optimal2050.github.io/multimod/r/reference/new_set.html)`(name, desc, data, …)`

[`new_mapping`](https://optimal2050.github.io/multimod/r/reference/new_mapping.html)`(name, dims, data, rule, …)`

A table of tuples, or a
[`mapping_rule()`](https://optimal2050.github.io/multimod/r/reference/mapping_rule.html):
a join of tables, semi- (`gate`) and anti-joined (`minus`).

[`new_parameter`](https://optimal2050.github.io/multimod/r/reference/new_parameter.html)`(name, dims, data, defVal, formula, …)`

`defVal` for absent tuples; `formula` (with `symbolic = TRUE`) defines
it by an expression.

[`new_variable`](https://optimal2050.github.io/multimod/r/reference/new_variable.html)`(name, dims, domain, vtype, bounds, …)`

`domain` names a mapping (`NULL`: the full product);
`vtype = "positive"` implies `lo = 0`; `bounds = list(lo, up)`.

[`new_equation`](https://optimal2050.github.io/multimod/r/reference/new_equation.html)`(name, dims, lhs, rhs, relation, domain, …)`

`relation` `"=="`, `"<="`, `">="`; `domain` an
[`ast_mapping()`](https://optimal2050.github.io/multimod/r/reference/ast_mapping.html).

[`new_model`](https://optimal2050.github.io/multimod/r/reference/new_model.html)`(name, sets, mappings, parameters, variables, equations, ...)`

`objectives =` passes through `...`.

Expressions are trees

``` r
d <- ast_dims("tech", "region")
lim <- ast_expression("*",
  ast_parameter("pAvail", dims = d),
  ast_variable("vCap", dims = d))
cat(as_gams(lim))
```

``` out
pAvail[tech,region] * vCap[tech,region]
```

- [`ast_variable()`](https://optimal2050.github.io/multimod/r/reference/ast_variable.html),
  [`ast_parameter()`](https://optimal2050.github.io/multimod/r/reference/ast_parameter.html):
  references, indexed by
  [`ast_dims()`](https://optimal2050.github.io/multimod/r/reference/ast_dims.html).
- `ast_expression(op, lhs, rhs)`: `+`, `*`, `/`, ...;
  [`ast_unary()`](https://optimal2050.github.io/multimod/r/reference/ast_unary.html):
  `-`, `not`;
  [`ast_constant()`](https://optimal2050.github.io/multimod/r/reference/ast_constant.html).
- [`ast_sum()`](https://optimal2050.github.io/multimod/r/reference/ast_sum.html),
  [`ast_prod()`](https://optimal2050.github.io/multimod/r/reference/ast_prod.html):
  over index symbols, with an optional domain.
- [`ast_mapping()`](https://optimal2050.github.io/multimod/r/reference/ast_mapping.html):
  a domain;
  [`ast_when()`](https://optimal2050.github.io/multimod/r/reference/ast_when.html):
  a condition (GAMS `$`).
- [`ast_shift()`](https://optimal2050.github.io/multimod/r/reference/ast_shift.html):
  lag or lead, `y-1`; `circular = TRUE` wraps.
- [`ast_setmin()`](https://optimal2050.github.io/multimod/r/reference/ast_setmin.html),
  [`ast_setmax()`](https://optimal2050.github.io/multimod/r/reference/ast_setmax.html),
  [`ast_func()`](https://optimal2050.github.io/multimod/r/reference/ast_func.html),
  [`ast_call()`](https://optimal2050.github.io/multimod/r/reference/ast_call.html).

[`node_type()`](https://optimal2050.github.io/multimod/r/reference/node_type.html)
names a node;
[`schema_node_types()`](https://optimal2050.github.io/multimod/r/reference/schema_node_types.html)
lists the 23 types,
[`ast_schema()`](https://optimal2050.github.io/multimod/r/reference/ast_schema.html)
their fields.

Equations as text

[`mm_equation`](https://optimal2050.github.io/multimod/r/reference/mm_equation.html)`(model, text, desc, lang)`

`lang` `"gmpl"` (default), `"gams"` or `"jump"`: one statement parsed
into the same AST; names resolve against the model.

``` r
cap <- mm_equation(toy,
  "eqCapTotal.. sum((tech, region),
   vCap(tech, region)) =l= 2000;",
  lang = "gams")
cat(as_gmpl(cap, model = toy))
```

``` out
s.t. eqCapTotal: sum{t in tech, r in region}(vCap[t,r]) <= 2000;
```

Name domain iterators after the sets, `{(tech,region) in mTR}`: with
other names
[`as_jump()`](https://optimal2050.github.io/multimod/r/reference/as_jump.html)
and the glpsol run fail.

Read a model

[`read_gmpl`](https://optimal2050.github.io/multimod/r/reference/read_gmpl.html)`(model_file, data_file, …)`

MathProg, from files or lines; with a data section, a model ready to
solve.

``` r
src <- c("set R;",
  "param d{r in R};",
  "var x{r in R} >= 0;",
  "minimize c: sum{r in R} x[r];",
  "s.t. meet{r in R}: x[r] >= d[r];",
  "data;", "set R := a b;",
  "param d := a 1 b 2;", "end;")
g <- read_gmpl(src)
solve_highs(g, attach = FALSE)$objective
```

``` out
[1] 3
```

[`read_gams`](https://optimal2050.github.io/multimod/r/reference/read_gams.html)`(file_or_text, include, strict, …)`

The linear subset of GAMS, includes expanded; a `model_structure` that
[`as_multimod()`](https://optimal2050.github.io/multimod/r/reference/as_multimod.html)
converts.

`export_model_source(dir = )` writes the bundled energyRt model as a
workspace with its GAMS, MathProg, JuMP and Pyomo sources. No Pyomo
reader.

Check and inspect

[`validate`](https://optimal2050.github.io/multimod/r/reference/validate.html)`(x, stop_on_error, …)`

Declared symbols, matching dimensions, an objective;
`stop_on_error = FALSE` returns `valid`, `errors`, `warnings`, `info`.

[`validate_ast`](https://optimal2050.github.io/multimod/r/reference/validate_ast.html)`(x, …)`

A node or model against the schema: the problems found.

[`add_index_aliases`](https://optimal2050.github.io/multimod/r/reference/add_index_aliases.html)`(model, index_aliases, overwrite)`

Derived from set names, or given; JuMP and MathProg code needs them
([`has_index_aliases()`](https://optimal2050.github.io/multimod/r/reference/has_index_aliases.html)).

``` r
unlist(toy$index_aliases)
```

``` out
  tech region 
   "h"    "r" 
```

[`plot()`](https://rdrr.io/r/graphics/plot.default.html) on a node, or
[`as_visNetwork()`](https://optimal2050.github.io/multimod/r/reference/as_visNetwork.html),
draws the tree as an HTML widget (visNetwork).

Render a node, write a model

[`as_gmpl()`](https://optimal2050.github.io/multimod/r/reference/as_gmpl.html),
[`as_jump()`](https://optimal2050.github.io/multimod/r/reference/as_jump.html),
[`as_pyomo()`](https://optimal2050.github.io/multimod/r/reference/as_pyomo.html),
[`as_gams()`](https://optimal2050.github.io/multimod/r/reference/as_gams.html),
[`as_latex()`](https://optimal2050.github.io/multimod/r/reference/as_latex.html)
render any node, declaration or equation; `model =` supplies the index
aliases.

``` r
e <- toy$equations$eqDemand
cat(as_pyomo(e, model = toy))
```

``` out
def _eqDemand_rule(model, r):
    if not (r in model.mR):
        return Constraint.Skip
    _expr = sum(model.vGen[tech, r] for tech in model.tech) >= model.pDemand[r]
    if _expr is True or _expr is False:
        return Constraint.Feasible if _expr else Constraint.Infeasible
    return _expr

model.eqDemand = Constraint(model.region, rule=_eqDemand_rule)
```

[`write_gmpl`](https://optimal2050.github.io/multimod/r/reference/write_gmpl.html)`(model, file, model_dir, INF, …)`

`model.mod`, `data.dat`; each parameter with a `default`; `Inf` becomes
`INF`, 1e20 by default.

[`write_jump`](https://optimal2050.github.io/multimod/r/reference/write_jump.html)`(model, model_dir, optimizer, data_mode, …)`

`model.jl`, `data.jl` reading the workspace at run time, or
`data_mode = "embedded"`.

[`write_pyomo`](https://optimal2050.github.io/multimod/r/reference/write_pyomo.html)`(model, model_dir, solver, export_vars, …)`

An `AbstractModel`: `model.py`, `data.py`.

[`write_gams`](https://optimal2050.github.io/multimod/r/reference/write_gams.html)`(model, file, …)`

Readable, not yet runnable without edits.

Without `file` or `model_dir`,
[`write_gmpl()`](https://optimal2050.github.io/multimod/r/reference/write_gmpl.html),
[`write_jump()`](https://optimal2050.github.io/multimod/r/reference/write_jump.html)
and
[`write_gams()`](https://optimal2050.github.io/multimod/r/reference/write_gams.html)
return the code. `model_dir` fills a workspace, saved first if empty:

``` r
<model_dir>/
  model.rds  metadata.json  format.txt
  sets/  mappings/  parameters/<name>/
  solvers/gmpl/   model.mod  data.dat
  solvers/jump/   model.jl   data.jl
  solvers/pyomo/  model.py   data.py
  variables/      loaded solutions
```

Assemble the LP

[`model_to_lp`](https://optimal2050.github.io/multimod/r/reference/model_to_lp.html)`(model, on_duplicate, on_empty_row, chunk_rows, …)`

Walks the equations over the data; no generated code.

``` r
lp <- model_to_lp(toy)
lp$row_index[c(1, 7, 9), c("symbol",
  "i1", "sense", "rhs")]
```

``` out
     symbol     i1  sense   rhs
     <char> <char> <char> <num>
1: eqCapLim   coal     <=     0
2: eqDemand  north     >=  1000
3:   eqCost   <NA>     ==     0
```

One row per domain tuple of an equation, one column per tuple of a
variable; `col_index` adds `lo`, `up`, `vtype`.

- `A` a sparse `dgCMatrix`; `obj`; `row_lo`/`row_up` (equal for `==`);
  `col_lo`/`col_up`; `maximum`.
- `on_empty_row`: a row without coefficients stops the build for
  `eqCns*` user constraints, warns otherwise.
- `on_duplicate`: two values for one tuple is an error unless `"last"`
  or `"first"`.
- Parts:
  [`build_row_index()`](https://optimal2050.github.io/multimod/r/reference/build_row_index.html),
  [`build_col_index()`](https://optimal2050.github.io/multimod/r/reference/build_col_index.html),
  [`build_triplets()`](https://optimal2050.github.io/multimod/r/reference/build_triplets.html).

Numbers and bounds

[`check_matrix_numbers`](https://optimal2050.github.io/multimod/r/reference/check_matrix_numbers.html)`(lp, small, large, …)`

Magnitudes of coefficients, RHS and bounds; `offenders_row`,
`offenders_col` name the families below `small`.

``` r
lb <- model_to_lp(big)
ck <- check_matrix_numbers(lb,
  verbose = FALSE)
ck$summary[1:3, c("section", "entries",
  "min_abs", "max_abs")]
```

``` out
    section entries    min_abs  max_abs
1   COLUMNS   47476 0.02083333 55555.56
2 OBJECTIVE       1 1.00000000     1.00
3       RHS   33597 1.00000000   300.00
```

![Non-zeros of the energyRt LP matrix, coloured by order of
magnitude](data:image/png;base64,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Izt06DB16tSchpnvgRASEsI6ZPbatWtnWrCek+++++748eNE9L///c9021f8YcdKSNYB8mfLli3m97wlS5YMHz6cdUTgeD744APT38137txpXvaa1eXLl033TmrUqFHu27ED5AmvWvml1+sXLVpERBcuXJg0aVJOu5osWbLE1OjYsSPrkNmrXr169erVcxlw+vRpU7L+4YcfNm/enHW8jgRr1gHy4fbt2++9956pvW7dOrznQcGYP301YcKEjIwMyaOiKIaHh5vaM2bMYB0sODa8ahVA7dq1TbswJSUl/fDDD9mO+f33302pp0wm69atG+uQoSRDsg5gLVEUzSs+1Wo1Pu0OBRYQEDBs2DAiio6ObteuXUpKivkho9GoUql2795NRHXr1n3zzTdZBwsODK9aBcPzvHnz2QEDBuzdu1cyYPv27W+99Zap/f3337u6urIOGUoyJOsA1jp48ODp06dN7W+++UaZlzlz5rAOGezX119/XbVqVSI6fvy4v7//hAkTNm3aNG/evMqVKy9evJiInJ2d//jjD57HqzQUHF61Cuydd94ZOXKkqd2xY8emTZt+9913W7ZsWbBgQUhIyDvvvGP6iOSoUaM++OAD1sFCCYc162AvdombWIeQh5UrV5rbeX7a3TSmGKI6eRDLJPJN1KhYh0AuLi7nz59/55139u3bl5GRIUmSypUrd+jQoQoVKrAO8wXikDDWITgese10hs9un69a1hhZaxfrEEir1YaEhHz66adGo/H06dPmX3tMXF1dV69ebf7DhZ3gg08X/iBgb1CzAbDW0aNHWYcAJYq7u/uePXtOnTo1cuTIqlWrymQyPz8/05569+/fr1GjBusAweHhVaswOI5TqVRxcXFr1qzp0qWLn58fz/Ply5fv1avX5s2bnz17Zm+ZOpRUnCiKrGMAAAAAAIBsoLIOAAAAAGCnkKwDAAAAANgpJOsAAAAAAHYKu8E4AKPRuHr1aiIaOHBgTvdRAwAAAICSB8m6A1i5cqXpnnOCIJhupAIAAAAApQGWwTiAy5cvSxoAAAAAUBogWQcAAAAAsFNI1gEAAAAA7BSSdQAAAAAAO4VkHQAAAADATiFZBwAAAACwU0jWAQAAAADsFJJ120hOTl6+fHnHjh19fX3d3d2bNWs2Y8aMa9eusY4LAAAAABwYbopkAxs3buzbt69erzf3nDx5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)

Non-zeros of the bundled energyRt model, 19 083 rows × 19 218 columns,
coloured by log10 \|a\|.

[`lp_bounds`](https://optimal2050.github.io/multimod/r/reference/lp_bounds.html)`(lp, objective, …)`

Bounds propagated to a fixed point: `lo_impl`, `up_impl` on `col_index`;
`$bounds` counts `tightened`, `fixed`, `open`, `infeasible`.

[`lp_presolve`](https://optimal2050.github.io/multimod/r/reference/lp_presolve.html)`(lp, steps, …)`

Drops doubleton rows `a x + b y = 0` with `x`; `$eliminated` keeps
`x = c y` for the way back.

Solve in R

[`solve_highs`](https://optimal2050.github.io/multimod/r/reference/solve_highs.html)`(model, lp, attach, control, …)`

HiGHS in this process (the highs package); `control` takes HiGHS
options.

``` r
s <- solve_highs(toy, attach = FALSE)
s$dual[s$dual$symbol == "eqDemand",
       c("symbol", "i1", "marginal")]
```

``` out
     symbol     i1 marginal
     <char> <char>    <num>
1: eqDemand  north 100.0000
2: eqDemand  south 163.3333
```

`objective`, `status_message`, `primal` (index, `value`,
`reduced_cost`), `dual` (`value`, `marginal`), `lp`. `attach = TRUE`
puts the values on the model.

[`mm_session`](https://optimal2050.github.io/multimod/r/reference/mm_session.html)`(model, control, …)`

An R6 session holding model, LP and solution: `$build_lp()`,
`$check_numbers()`, `$solve()`, `$write_mps()`, `$read_solution()`; each
returns the session.

``` r
ss <- mm_session(toy)
ss$build_lp()$solve()
ss$solution$objective
```

``` out
[1] 198000
```

The MPS bundle

[`write_mps`](https://optimal2050.github.io/multimod/r/reference/write_mps.html)`(model, file, format, stream, presolve, substitute, …)`

Positional names `c0`, `r0`; the map back in `<base>_col_index`,
`_row_index` (parquet, ipc, csv). The file alone cannot be decoded.

``` r
f <- file.path(tempdir(), "toy.mps")
write_mps(toy, f, format = "csv")
run <- solve_mps(f)
sol <- read_mps_solution(run$sol_file,
  index_dir = tempdir(), format = "csv")
sol$objective
```

``` out
[1] 198000
```

[`solve_mps`](https://optimal2050.github.io/multimod/r/reference/solve_mps.html)`(file, solver, where, control, …)`

`"highs"` in R, `"julia_highs"` (HiPO), `"cuopt"` locally or `"wsl"`;
writes a `.sol` file.

[`read_mps_solution`](https://optimal2050.github.io/multimod/r/reference/read_mps_solution.html)`(sol, index_dir, format, substituted, …)`

Same shape as
[`solve_highs()`](https://optimal2050.github.io/multimod/r/reference/solve_highs.html);
presolved and substituted columns restored.

[`write_solution`](https://optimal2050.github.io/multimod/r/reference/write_solution.html)`(solution, dir, format, …)`

One file per variable with named index columns;
[`write_energyrt_output()`](https://optimal2050.github.io/multimod/r/reference/write_energyrt_output.html)
in energyRt's layout.

Solver paths

|  |  |
|----|----|
| 1 | option: [`set_multimod_glpsol()`](https://optimal2050.github.io/multimod/r/reference/multimod-config.html), `_julia()`, `_python()` |
| 2 | env: `MULTIMOD_GLPSOL`, `_JULIA`, `_PYTHON` |
| 3 | `.multimod.yml`, then the user `config.yml` |
| 4 | found: glpsol package, conda env `multimod`, `PATH` |

[`multimod_config_show`](https://optimal2050.github.io/multimod/r/reference/multimod-config.html)`(, …)`

Each path and where it comes from;
[`multimod_config_write()`](https://optimal2050.github.io/multimod/r/reference/multimod-config.html)
writes the YAML.

[`mm_setup_python`](https://optimal2050.github.io/multimod/r/reference/mm_setup_python.html)`(env_name, packages, …)`

A conda env with pyomo, highspy, pyarrow: the only function that
installs.
[`mm_check_python()`](https://optimal2050.github.io/multimod/r/reference/mm_check_python.html)
tests one.

Through generated code

[`solve_gmpl`](https://optimal2050.github.io/multimod/r/reference/solve_gmpl.html)`(model, model_dir, timeout, …)`

`glpsol` in `solvers/gmpl/`.

``` r
ws <- tempfile("toy-")
dir.create(ws)
write_gmpl(toy, model_dir = ws)
gl <- solve_gmpl(toy, ws, verbose = FALSE)
gl$model$variables$vGen$solution
```

``` out
  tech region value
1 coal  south   600
2 wind  north  1000
```

Non-zeros only; the matrix route reports every column.

[`solve_jump`](https://optimal2050.github.io/multimod/r/reference/solve_jump.html)`(model, model_dir, method, timeout, …)`

`julia model.jl`: `method` `"system"`, `"juliacall"` or `"background"`.

[`solve_pyomo`](https://optimal2050.github.io/multimod/r/reference/solve_pyomo.html)`(model, model_dir, solver, load_results, …)`

`python model.py`; `solver` passed as `PYOMO_SOLVER`.

Each returns `success`, `objective`, `status`; `load_results` fills
`$model$variables[[v]]$solution` (Pyomo: written with
`export_vars = TRUE`).

When routes disagree

- Rows per equation first: `table(lp$row_index$symbol)` against
  `constraint_stats.csv`.
- Defaults: matrix and JuMP take `defVal`, MathProg its written
  `default` (`defVal` or 0).
- `Inf` in data: rows dropped from the matrix, 1e20 in MathProg
  (`INF =`).
- No index aliases: `sum{}` without an iterator.

Large models

- `options(multimod.engine = "native")`: equations with a native plan
  run in the multithreaded C++17 executor, the rest in R.
- `write_mps(stream = TRUE)`: blocks spooled to `<file>.parts/`, then
  merged; the matrix never sits in R.
- `presolve = TRUE`: doubleton rows and proportional columns go while
  writing.
- `substitute =`: definitions eliminated at build time, rebuilt on
  reading.

``` r
f2 <- file.path(tempdir(), "s", "toy.mps")
dir.create(dirname(f2))
op <- options(multimod.engine = "native")
write_mps(toy, f2, format = "csv",
  stream = TRUE, substitute = "eqCost")
options(op)
list.files(dirname(f2))
```

``` out
[1] "toy.mps"           "toy_col_index.csv"
[3] "toy_dim_names.csv" "toy_objective.csv"
[5] "toy_row_index.csv" "toy_subst"        
[7] "toy_symbols.csv"  
```

[`read_mps_solution()`](https://optimal2050.github.io/multimod/r/reference/read_mps_solution.html)
rebuilds `vCost` from `toy_subst/` and adds the constant of
`toy_objective.csv`.

[`objective_chain`](https://optimal2050.github.io/multimod/r/reference/objective_chain.html)`(model, stop_dims)`

The definitions the objective rests on: candidates for `substitute`.

cuOpt: `control = list(method, time_limit, presolve)`;
[`cuopt_watchdog()`](https://optimal2050.github.io/multimod/r/reference/cuopt_watchdog.html)
stops a run that diverges or stalls.

Workspace and data

[`save_model`](https://optimal2050.github.io/multimod/r/reference/save_model.html)`(model, path, format, keep_in_memory, …)`

Structure in `model.rds` (or JSON), a file per symbol: parquet
(default), ipc, csv.

[`get_data`](https://optimal2050.github.io/multimod/r/reference/get_data.html)`(model, name, type, …)`

A table from memory or disk, memoised
([`clear_data_cache()`](https://optimal2050.github.io/multimod/r/reference/clear_data_cache.html)).

``` r
w <- tempfile("ws-")
t2 <- save_model(toy, w, format = "csv",
  keep_in_memory = FALSE, verbose = FALSE)
get_data(t2, "pDemand")
```

``` out
  region value
1  north  1000
2  south   600
```

[`load_model()`](https://optimal2050.github.io/multimod/r/reference/load_model.html)
reads it back;
[`update_parameter()`](https://optimal2050.github.io/multimod/r/reference/update_parameter.html),
[`update_mapping()`](https://optimal2050.github.io/multimod/r/reference/update_mapping.html),
[`add_set_data()`](https://optimal2050.github.io/multimod/r/reference/add_set_data.html)
change data (`auto_save`: on disk too);
[`model_to_json()`](https://optimal2050.github.io/multimod/r/reference/model_to_json.html),
[`model_from_json()`](https://optimal2050.github.io/multimod/r/reference/model_from_json.html):
neutral JSON.

Fold and trim

[`create_fold_spec`](https://optimal2050.github.io/multimod/r/reference/create_fold_spec.html)`(model, fold_dims, …)`

Per parameter: is it constant along a dimension within each group of a
validation mapping?

``` r
sp <- create_fold_spec(big,
  list(timeslice = list(
    tech = "mTechTimeslice",
    comm = "mCommTimeslice")),
  verbose = FALSE)
bf <- fold_model(big, sp, verbose = FALSE)
get_fold_summary(bf, "data.frame")[1:2,
  c("parameter", "compression")]
```

``` out
      parameter compression
1 pTechCinp2use       12.0x
2     pTechAfLo       12.0x
```

[`trim_model`](https://optimal2050.github.io/multimod/r/reference/trim_model.html)`(model, strategy, …)`

Flags symbols without data or instances, deletes nothing;
[`get_trim_summary()`](https://optimal2050.github.io/multimod/r/reference/get_trim_summary.html)
counts them: on the folded model 103 of 153 equations, 160 of 324
mappings.

Same optimum; the matrix and the MathProg, JuMP, Pyomo, LaTeX writers
honour both.
[`unfold_model()`](https://optimal2050.github.io/multimod/r/reference/unfold_model.html),
[`untrim_model()`](https://optimal2050.github.io/multimod/r/reference/untrim_model.html);
[`analyze_parameter_redundancy()`](https://optimal2050.github.io/multimod/r/reference/analyze_parameter_redundancy.html)
measures first.

LaTeX

![The eqTechAfUp equation of the energyRt model, compiled from
write_latex()](data:image/png;base64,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)

[`write_latex`](https://optimal2050.github.io/multimod/r/reference/write_latex.html)`(x, file, ...)`

An equation or the whole model as `.tex`; `file = NULL` returns the
source.

``` r
eq <- big$equations$eqTechAfUp
write_latex(eq, file = "eq.tex",
  alias_map = as.list(big$index_aliases))
```

Long sums broken into lines, conditions under `where:`. A model:
`title`, `include_*` sections, `model_view = "full"` marks folded and
trimmed parts.
