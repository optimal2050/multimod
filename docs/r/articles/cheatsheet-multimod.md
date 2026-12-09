# Cheat sheet: Models across languages

One linear model as an abstract syntax tree (AST): read from GAMS and
MathProg or declared in R, rendered to MathProg, JuMP, Pyomo, GAMS and
LaTeX, solved from its matrix with HiGHS or cuOpt, or through generated
code

[PDF, A4, 2
pages](https://optimal2050.github.io/multimod/r/cheatsheets/multimod-cheatsheet.pdf)
· multimod 0.6.0.9000 (dev) · 2026-12-05

The round trip

``` r
library(multimod)
library(dplyr)
toy <- example_models$toy  # a shipped model
toy$equations$eqDemand |>
  as_gmpl(model = toy) |>
  cat()
```

``` out
s.t. eqDemand{r in mR}: sum{t in tech} vGen[t,r] >= pDemand[r];
```

``` r
sol <- solve_highs(toy, attach = FALSE)
sol$objective
```

``` out
[1] 198000
```

``` r
sol$primal |>
  filter(value > 0) |>
  select(symbol, i1, i2, value)
```

``` out
   symbol     i1     i2       value
   <char> <char> <char>       <num>
1:   vCap   wind  north   1111.1111
2:   vCap   coal  south    666.6667
3:   vGen   wind  north   1000.0000
4:   vGen   coal  south    600.0000
5:  vCost   <NA>   <NA> 198000.0000
```

Routes and what each needs

|  |  |  |
|----|----|----|
| **route** | **needs** | **returns; use when** |
| [`solve_highs()`](https://optimal2050.github.io/multimod/r/reference/solve_highs.html) | the highs R package | primal, duals, reduced costs; fits in memory, repeated solves |
| [`write_mps()`](https://optimal2050.github.io/multimod/r/reference/write_mps.html) | highs | an MPS file + index tables; the solver runs elsewhere |
| `write_mps(stream = TRUE)` | compiled multimod, arrow | the same bundle, block by block; large models |
| [`solve_mps()`](https://optimal2050.github.io/multimod/r/reference/solve_mps.html) | HiGHS in R or Julia, cuOpt | status, objective, a solution file; an MPS bundle, a local GPU |
| [`solve_gmpl()`](https://optimal2050.github.io/multimod/r/reference/solve_gmpl.html) | `glpsol` | primal values; a small LP, a readable model file |
| [`solve_jump()`](https://optimal2050.github.io/multimod/r/reference/solve_jump.html) | Julia with JuMP | primal values, build statistics; a large model, any JuMP solver |
| [`solve_pyomo()`](https://optimal2050.github.io/multimod/r/reference/solve_pyomo.html) | Python with pyomo | primal values, status; the results continue in Python |
| [`write_gams()`](https://optimal2050.github.io/multimod/r/reference/write_gams.html) | GAMS elsewhere | GAMS source; hand-over to a GAMS installation |

One model object, its data and its workspace are behind every route. The
first four are the **matrix route**: no code is generated. The others
render the model and leave the solve to that toolchain.

Where it sits

**energyRt** builds the energy model; **multimod** is its model compiler
and matrix solver: scenario → AST model → LP matrix → solution.

``` r
library(energyRt)
create_project(file.path(tempdir(), "topia"))
HOR <- newHorizon(intervals = data.frame(
    start = 2026, mid = 2030, end = 2035),
  force_BY_interval_to_1_year = FALSE)
TOPIA_Z3 <- build_topia("Z3", horizon = HOR,
  calendar = "d365_h24_1dps", as = "model")
BASE <- interpolate_model(TOPIA_Z3, name = "BASE")
mm <- multimod::as_multimod(BASE)  # the hand-over
BASE <- solve_model(TOPIA_Z3, name = "BASE",
  solver = solver_options$mm_highs)  # all of it
```

- [`as_multimod()`](https://optimal2050.github.io/multimod/r/reference/as_multimod.html)
  on a scenario is
  [`energyRt::multimod_from_energyRt()`](https://energyRt.org/reference/multimod_from_energyRt.html);
  `mm` takes every route of this sheet.
- The presets are energyRt's: `solver_options$mm_highs`,
  `mm_highs_barrier`, `mm_cuopt_wsl`, ... run the matrix route;
  `energyRt::mm_run(dir)` solves a written run folder.
- **multimod has no presets**: `solve_highs(control = )`,
  `solve_mps(solver = , where = , control = )`.

Get a model

``` r
toy <- example_models$toy
big <- example_models$energyRt$multimod
```

`toy`: built in R; `big`: an energy model read from GAMS.

[`read_gmpl`](https://optimal2050.github.io/multimod/r/reference/read_gmpl.html)`(model_file, data_file, …)`

MathProg, files or lines; with data, ready to solve.

[`read_gams`](https://optimal2050.github.io/multimod/r/reference/read_gams.html)`(file_or_text, include, strict, …)`

The linear subset of GAMS;
[`as_multimod()`](https://optimal2050.github.io/multimod/r/reference/as_multimod.html)
converts the `model_structure` both readers return.

``` r
ws_big <- file.path(tempdir(), "big")
export_model_source("energyrt", ws_big)
big_mod <- file.path(ws_big, "solvers",
    "gmpl", "model.mod") |>
  read_gmpl()
big_gms <- file.path(ws_big, "solvers",
    "gams", "model.gms") |>
  read_gams() |>
  as_multimod()
```

[`export_model_source()`](https://optimal2050.github.io/multimod/r/reference/export_model_source.html)
writes `big` with its GAMS, MathProg, JuMP and Pyomo sources. No Pyomo
reader.

Inspect and check

``` r
toy
```

``` out
Model: toy
Description: two-region capacity expansion toy model
Language:  multimod 
Sets:  2 
Mappings:  2 
Aliases:  0 
Parameters:  4 
Variables:  3 
Equations:  3 
```

- Every part prints (`toy$equations$eqCost`); `plot(eq)`,
  `as_visNetwork(eq)` draw a node as a tree.
- `validate(toy)`: declared symbols, dimensions, an objective;
  `stop_on_error = FALSE` returns the findings.
- [`add_index_aliases()`](https://optimal2050.github.io/multimod/r/reference/add_index_aliases.html):
  short iterators for generated code (`toy$index_aliases`: `h`, `r`).

One equation, five languages

``` r
eq <- toy$equations$eqDemand
as_gmpl(eq, model = toy) |> cat()
```

``` out
s.t. eqDemand{r in mR}: sum{t in tech} vGen[t,r] >= pDemand[r];
```

``` r
as_jump(eq, model = toy) |> cat()
```

``` out
@constraint(
    model,
    eqDemand[(r) in mR],
    sum(vGen[(h, r)] for h in tech) >= get(pDemand, r, pDemandDef)
)
```

``` r
as_pyomo(eq, model = toy) |> cat()
```

``` out
def _eqDemand_rule(model, r):
    if not (r in model.mR):
        return Constraint.Skip
    _expr = sum(model.vGen[tech, r] for tech in model.tech) >= model.pDemand[r]
…
```

``` r
as_gams(eq) |> cat()
```

``` out
eqDemand[region]$mR[region]..
  sum(tech, vGen[tech,region]) =g=
  pDemand[region];
```

``` r
write_latex(eq, file = "eq.tex")
```

![The eqDemand equation of the toy model, compiled from
write_latex()](data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAABCwAAAD6CAAAAABPUYltAAAAIGNIUk0AAHomAACAhAAA+gAAAIDoAAB1MAAA6mAAADqYAAAXcJy6UTwAAAACYktHRAD/h4/MvwAAAAlwSFlzAAAuIwAALiMBeKU/dgAAAAd0SU1FB+oMBRETFgH6svMAAFfRSURBVHja7Z13YBRFG8afvV5SLr0XIARCCBB671VBQIooYkFAERRFUCwoYgP5bKiAUkRQQYpSpUjvvUNCJ5Dey/Wy7/fHXvolHAESkPn9AXuzM+/OzO4+mfLOLEdgMBiM2yOq6QwwGIyHAyYWDAbDKZhYMBgMp2BiwWAwnIKJBYPBcAomFgwGwymYWDAYDKdgYsFgMJyCiQWDwXAKJhYMBsMpmFgwGAynYGLBYDCcgokFg8FwCiYWDAbDKZhYMBgMp2BiwWAwnIKJBYPBcAomFgwGwymYWDAYDKdgYsFgMJyCiQWDwXAKJhYMBsMpmFgwGAynkNwDG4bMMgFKzb0wezcUpGn1Op2xWd17ZI9PytRrdZZ2wTVVIENSnk6rE3f0ruj8iaRuXjWVuVJcPRMdWdN5YMW8P9Dds7acUUmtsTuM98BylZmtAAD5gntl73OhXO/VVHnynwEAqH6v4Lx2rBidc2oqdyX5WwHl9ZrOBCvmfeFeNAH8ngDSTliA0CYAYDPoM5Lmzot6pU9EjUlgrd6ZZ/LvoT239nnneaBjTZWHC2mXFQ/IG1Rwft8CGxKvNK+OrFy6qWnGVXg2YaQRhq1jaqKOqpNHpJhluUeis04D4CUiIuK1yQfmdAPErf8215wKJvW7ly0La+bvMsC9oMaKY0yfAaC+oYLTswF0Tq2OjBxvLg8/XvHpfXLA9XQNVFD18ogUswz3YYCTUwe0eXnZ9y62Q68usdaYCLr530trYq+bPNDKpcaKI/c5AqCTooLTPeug7kzf6sjI+8dMN85WfLpJe3h/1bD666eaeUSKWYb7NBIp8nnZOlWbMrVe+xorGXf3JkpgOWkFutRYYQDjDgCPVXS23tGs2tUysZW6B+BaVnxe/e9lH49qr5xq5xEpZhnu2xMmfbE/kPJyck0X8B6ReBOQt67BDJzQAeoOFZ72iKieSfDDViC0XiURuMhH4iV6RIpZmvv3iLm/ygEXZtZ0Ae8RCclArRqbOAVwmAda1PwDesQGdGHOOY8m9/G+t2kAYPnJmi7hveFGChBdg+8qHbUBXWu6FqA/Y6vZ3hijBrnNmAXl6E0iuUZZcgCADHqrzFUKgPIMARWn5YZNBfJ3xhYFGPKMNqmLxq5PNqvVarWqXQDSaaFwsedEp7PJ3Evmii/It/ASubuq6Po2q9Vq5d3lgE2n51QupUcnrFoTqdTie1VBvE5nVnpYz1gginIrEW7UGkntKi3MU7Ze7iUGAGOuUezqJgIAytPblK7yMgaNWoPETVUizwV5Yi8ZAFhzdWKlpmzOrVo9r/JISgCkFfRCbPkFSndZyTtUoLXI1eqK/hDoc+ChsifklRohgwatQap2KxvVXGDkFa72YVWLDZcTAdd6Rk7q2LYujyu6T+Zss7sbJxTQpnBR3W4MyVxg5EvUFp9fINcIhTJmKHxKFldrMMtc1SVKo1EDoBytWO0q1J4tV6dylxaZquBPYn6+2FsKwJJjkLmqi/JnKzBYStgHeL3OpHaTFgeULKa9xo06Iy/XlLjXuQUybzEAmHOMEpX7f6IxVqlYGA/sicvSitzCWj1WNLdAR/ZdzDa4BHXr5IKs/11ZVUnyVgBMJ3X2ar/1z+mbeWalX71ezeUAMmcVmIwm08iBSF55KgOuER16cEDausMZFnVw566udhuWvTuvp+itCrfAmC7RQo3v+1tvMpoUbzXD4S1XsjnPun0bFz+It3aeSywgz4iOTe9N/ZzccS5Dp4nqfRJwiyp6XqwXDpxOy+d9ovs3Fn7/uiXTrfmwOlz+zn+v50sDmg0J5mxnN53LtGpq9ynVHkjavT81RxHa57Hzt5oGAQC/c2miNHJgRxGO/HMuXaap93jLkvfEdHDH1SyrZ/OgFCAsxGEWDQv3p2pih9cp/M2f2xiXoXP1bTHQoZLTqV/iuFqP9xUhbv3JFJum9hOdJMjfvCcxT+nd9vGSl6Bbe44n5ls0tR7vIAWwd7UJadcA7luNqOFLsvKWLVvW3hSFDO4iBYDU+Yd1QV2HqXBr04Eks3tgpwHKSqqZv7bveEq+1bNu37bCvTT8uifVtfEz9ThA++U+zYROhTG1O49dydWrfXv09AIAOvvLeYT3HCC68Pe5dKl37JN1AOT8cijdu/mIICHFgfXK0Q5qwrZlebI8cmB72r/xYrZLQLvBglJqdxy7mqtX+3Xv5WmvhbPbz2ZovesMjjhInVVliykU/Py+s5m5NreQ5r0C7Q/IqnVpqpinGnHGvVsu5Sk8mjxR/78gF5VMq+Y84y8JmbZu6XCla9Pd9rDrzwQrEPXam218x6bRH2rvwrgl/CyKuAYA7a4QEZFpfpSLeuhvaz8NlgRP44nosqAh3/B/NGjz5lc9IfGbZabD7Vq++u0TMs77A73dxtf+4vY/bVr/ZStOGfmdEPidFAB8Nts+qtvrw88bQNpwU+EVLYuauEubfTh/atvgoU/cAz+L3EmhSpcxX/RRBiuBOkXuBbmT66hl3aZ90loefoCIiD7WtB8gknW7mTTIO2bytIZQtrtlmBPp/vRnL3IS/1XF9mwbW2sk7T99K8B7QKh3byIi2h6lGR/IhS/TvhUcNmrmQIW43hq+OEHqsACpx8RpTeR+UmBApqM86od69psAeY/CGjMvrq9oM2X25EiXVtcdxb/STvNeJOc90/hVLf+nZoxy5fw/Nl/u4d36vY8aQD00sTii4dsG7lyTdz7vLwlYRkQ0pcRT85iuvGHrguDab0Wgzl88EfFDNGNawe0l64YWrt2nvePFeYyyVVzP+s/ru6HVe5/1kgYL99LwgmfPNyDrnEFEb8mBFnYfEsv6Vt7SkHFfjJRp3sgjIkroqPmgPuc55c+G0t6fTYtStkkj0vX3GjoByr6Cl8/FIJF0qoNrrq0dMMaHi1j6QYD3iK/eCHTrm09ElnUtvKWh4754UeoxMU+41++FKV2e/3KIW0gHX583ici6sEQxiYgo8ZVwlfqJ6VNjRW5djgpB87yih6vFLY/mPedX/81P2orkbc/f5aP4IFCxWPDnwiDqlkNEljluiNzPExF/tDGg+ZqIaLHHS5l1UKlY6ACg4WkiIuPnKngttBBRXisO4y1ElhuHGwL46q+GX1mJ8joB3qsPBUzKJsrvArjYK/2aGHBNJKKsZ0WQfssTEeVf2xYK+Kx9M+hvG9HWQOCJdCG2fgIHxVcGIrLO98Ldi8XVx0Rcs2NE/DscgNb5Qqj1ZChEkbuIKLkP6uUT0YGAgNMnFMDLtb3/ZyY6BeD56cquaUT0FCC5WGjPNFsO+ZdmogN1AEgsRJQzRLI+YyDQvKt8wE2i1G5AmxuF8W17QyEeqCWyDQDAve/Ix61gFJ7XXwYw3x6w3Uc+nyeybQjkxvEOEkwWf21+Gwgc4tb0ApFuHBD2RbDvbCPRKk+IZloLb/+1nuCClhIR/x4nzSAi7akju/sAkjePHDmV68DwRr/amdk9gEGZRLSIG569GsAbfrX3EtHvAH6uqJptF1uAC1tHRLpXOFk2EeneEA/SXgbwLZFZDsBrIxER5U9TwXViHhGtFYk3ExG9J5phnQpwEu8/iQyfSjGc8gZJJhrPAfiDiIgmARhd/qIpj0m2JHUFxKLa+4iSnxJxXxHlfaiE66R8IlojEm8lIro1QITIHTzx33AA6tmINvrVKi4mEdmORUDU7ChPpOsDRKYREZ1vIj1wMQIYHO02OY/oojcw9O4exQeCisXiahcgWnjO9U8DQ/VElNAOUM80EBGZF/q2QeViwXMAah0iIvrVBZgoPOvHgiBZSUREHwF4re96nogsnwJcvzbzbUREnwIYJpjYDABbiIjO+gCac0Ko5SnAc0z/m0REye0BxT4iIip4B5B/ab/4ev+7Fou0JzkE/EtEpAsEMFYItf5TB1z7S0IJpP5HiYzvSF+lPXIA/ivNRGQCIFO+kk5ENB3A93Z72lliSD4mIrK8LgZiiYgOenTkk/sAUH2kJSLLEEB5qLD+9seC63yNiCjeA3Bf6iCPtt+9wm/RYgCvCgGm9sKrcaM58Ji+fIIUv4ZXTOMAyF/OIyJ+BiCS1N3KE9HBIKBXoY9oXFcRaq23ERHtcMdaITCzMeC33nFt5cd6bKazjYA2N4myoz1X0AIA4u7niAT9fLKipsWRVhyi9xAR0R9qbCXi1/iF3KClAJ4jsjYHoFlORJQ3TgrxdKFRE4SPiSjVP+qC9U0AIetJWMETZv3RJTaZvgXwFhFRQXsAf5a/6Ca3HnS9PYCmN4hoBICRlDdWCvGnhfY/IaLUIRzc1/JEZAwFMJQov2mJYhKRZbUP0Fs4vsgBAy1E1jnKwXQqHIDbzwYiMgUArlZ66KlQLExfyMG9Y18N9g+gPE7EPw+ghf3PeM4g3EYsSAwgYDcRXfcDxNft6YYB/fKIiGYAqDXZQETEL+IA2VjhcfoNQIQQ+aYnoLlBRMR3AfC6EGoZAUjrCg+wsQ+ARUREtMYX6Jhtv3Zq57sVC+tzImCShYjIFgRguRB8oRmHoHU2IiLbW6KAU0QXm+MYzZMA0l+tRESZAND9FhERjQcwXUjI/+kDdMgiIuLfEgMTiIhG4is6HwOIxhmIiPL6Athpz4C+Kwf3JTYiogRPoM4RB5nM7IufydwLwBwh4F8RFhARHZGAG+PgAX0fowq0XQGu3y0iIstHAHw3EBHRFl+glV1fdP1EkHwu3P6NCmwWQs8rgAaXHVfXTG5INv+7KzAgg+h3RYOb9AKA8AM8EdFWAN0sjhPmdhfBdY6ZiIhfIMNuIu0Q7luyDALwERGdaAl4/UNEpnckwAChfWdywwwimoYReeaegOxtPZGlEYDHEjrjNzLFAviRiOhEXUBztfxVn8ZCOlwX8FhHRCYFwE0zTZYAA4vsf0lkHskBrxY/AguIZnKDi4tJRLvqAhH2P2I2f0B8jiinJ3bQ396A5BsrEVGaLwA9PfRUKBYpsYDrr/YfBgXwFtFxMYCvC2Ms4G4nFhyA8INE9DaARvZA2wwRIg8TCWLhaR8MWSYDlPuF4w0AxMJzzu/p0fOI0JieAKCVEMHyHIBugprTAADvExHlPs8BUwub6mnd7lYslooAqdBXvsABSBGCX+KAAcJfn7hmiNYSbZaF2mgkBwwSxO4AANibBz2L298JnQDRHBsRUfYTAFYQkVGt2Uk7VECUMCCS0KG4C0ZTRUB9ocG/HkBrR23/0wofCx0JABR2DZ8IdDUQ0Y2mqH+lfHxzoGI2ZbsDPn/zREQFowCMF4rzqxvQz/7n4XMR4CEIr20olDlC6BwA3R3/iTR5KObx2pGA+BMrWZ/nnuR5HwDThZv3A4CnKqjnKRwQJQwQ5PSBKo/optIri05HALKLREQHIxF8log2+gDS60Ki6ZBuIzLXls8ivQbw30tENBjwvPyvzN9Ke5SAPJuIaJkH0D6r3EWNKs9TtEoB9EoiIj4GCElb7w1I7U/Vx5DuIFqmBmRCxcZxABLI5KGYW1RMIkofwAGfFMpgKIBfia4o/HX0mQToJijPcU/A01GX8CGjwtmQ5HOAqtCxQBF7EAeADTYA3QpjRHFU+dipngColYBhJ4Ba9lBRqFtuVpFjp6qR8D/HAXXsE2QcAJtZCQBch62FMb0B5JSwXtu3OLYBADJOELjw2/mvTyxwEKj4vnxY9gIeGOAHAPiXgCbChNDpJQRpHxXImHNt6nG/b9SAR68+orRrBPELwoj3fgAtWwlVcBiAfd+DffuB2k1FAJCUAATWBmDrE1QPp/TgmtcHACQmAYH2FSg3Z/HAIHcAwGYAMe4Ocq7s3V7C/5sNPG6/VxZgR/BjXaJ91mXXl5aPb+tp6YJDeUBwJ2Fa8zzg2VmYSI3XARHC3OP1b3lghAdgyrv19Qr3LzVC6k0A2jmeleZ7KzpxmVuBwHZiUOMeL3NnMgDpSGFyYxeACvw+L31NwBA3wJiXMGOT51w3QNy7hQvtSwE6+gNAoxaXXMOA/OWZQNcgwKpNWfGZ7PmmAN8tvwcO5gIeDQFgYWvDoIi83r3EtvVmYKAHAGt8HhBbfiLG2icixHrGCC7KCwC39neXl/hlWUC3QMCqTVn+ueyFWOQs0wE9hKdyPwH1Q8H3kXUuKiaAw5sJwW3tD502CUA2IO3dSp4fb4WovzCKf9oI1Lu3yw9qhArfrZMWgK4fKI52DTgOQFy/MIbidrZTAMDDDbiVA4AvtHWLgzavMI68xNS+u9yxnfxrqQXagr2lAznXspN3udcBseJ290TFOwh0dOH9cQAGAwBoB4AnhOCvLQCXvUybmnrpsLXHqz0AtFwH3EgCgoStdmz7APQVYu/NA9ztnibzrUBdYYLzVgJQ1weAaiWA/YCsoQoA6Eoy0MC+ic0iI4BBAAB+KypYH1/3byB9vwmK/vZ3uM9cK7KWLlU17D3KgVZA8QuAjQCaCOKSFQf4C1sJZF+wQdZUMLM2F4B6uSE95frRlKYvPSsk1u0F0AkOUfwB4J9EoF4zQPLmm8AeAI2E6UvdTgAVeIn8ZgaA5br0lGuHc9uMHgQg8C8g94AO4p5CrRCauQJXDxCgXm3JSkk6cTngqbEegPxnAOsANNEAgNtbAJqtBVIO2SAbBgD5F3jIYso/qupVgP4YoKovB4BaHwDHDxGgXmXKTkk6cTnwqbEanD4B4HHhEdgPoCeg+L1EMQH8YATqRtuNHrUBcAdC/wYyLwFe9UQAYD1mrLDaHioqblkAyP688C3KBHxhyQLgLnPKLgCcBcDVDgByzQB2nbYHG/KhKJJ6WYnpZ4mjqWjj/j+P5enVdYL0pcM5aVlZ0OoAqaMXpBRTHTWHHCiM5UQm4CM8EWnxAPoBAHK2AbDM5CxGt8hRPRoXuZ9cTwYaaISauwaglxC8GkAvQQ+TDwDiBp4AwMflAZGFm17RfkAlCIrpiBHiGGGCv2AXgPAYAMDVq6jwZQOuHAUiY+1l6DbpKwsA/ZEzR1arHMenDShywzyZC/jXBgCknAeCIzgAMBy2AJjLWQ3yOo/1ah5kv+dHcwFVJavI6EcATxTK/24UrXzbkwW4tHGYRrsPAGZzVr06YnDPZoGF7ZbUQ0BgCwkApN9CLwAXEwBs2WUzUnDs+I61Cr2maC2AHqWNnr8E1G8IALnnAd86jv+CmI4BHtFFPy/eBLB5p81IwbGvdailBn8uGfAUHHayLhbf1BLFTNsFiBoWuoztA4BQ4TjzIhAqeK2kxvGQ1dhWKPeQCsVCCiBkSelFowTgDlwjjwBQNFcAYg7A6K9uF9/BLbWdnbibd207aoAEn+27TXIioTdTOfLbRbBTcJYHGmsAAOdzgSBh35lrWgBjJ3Eyd3XJ2JY4XZFYXMwCwoROV9YWgBstRNlkBuQtRABgOUJQRBW+ymdSAbXg3KXbBng1F6r4agqAXsL92c4D9cIqyuq2DHDNCzcakk0NnZVmsRKMm6dWUONXEgCus3C8HeAaCh5w564A9QXdyEohoN93nMStlE/nNgBd1KiQ3ecB2dP2H2mXAa63cGeWABjmOGFKJoBhn3NSN9dS4eeuAvWEOk+6quwHIM4KRH0TKVZ7lPqjcvUGwHUrldZ2Kg1o6QcAaZeAoHDH2T2TDngUbSdEcVagwbcRxfbNJ3ggUujtXkkDvKPLFXOTCZC0tsfnNwOQt7LnPxcIFRYTXYoD6tfCw0+FYhEGwGoqFST1AJBnc1YuDCsBBPQA4CUHUJWNq0xLJ+Wh4ee9b9teAABXlR7We7aBhikVQAPhhT6bD7SWgOc4ZNoADCx35/UnAHWUHAAoPgdoKjR8d+YBtToDNjFwHoBM0ATLUcC9oRAM/AWgofBIHr8EBLUAeBGQoQPQGQBA2wAMAGwiR1poXgW4dFeA5zhYM22BY585cer0+VNW/PqpY6fJnQCihD961l0A11YIXg1IW/iASASdDkDnsqW07IG9N8Y7FGXbAgDPeUPYJSUuCwgWOma39gOSVwrLW5p8I4De5V+l7YBIqBU6nTrCHUA6gNqx5Tbt2AugfmipIMNRQNHYBQD2WsGFBjm+xRsARHsW/UwHUKdJCcdyWwqAOkJ37XIG0EQYTLItLC7mFQCSJvb4l24AGGYfcdoDSBq4AoDtaBq45kGge7xrQvVToRNqjBugzy0d1gSAOcFZ0/9eBfBKPQABIQCuVSF3Oz7Ig+/ifk5pBVzDAEs+ORX39ljyAWmkAgD0F4xAK0n6tDFGWABwLcrFNpwEvIURPEOcAWiqBADjTi0wQGxb8eIaIBWAl/BSXE4A3KOx5MXtBGANAOEvMOYQ0Nkf8146CGjNgFLonWSeBdAfJ8e9Y3GQ0+1xgH83XHh+kdE057kRv5B7lzd//m0CB73ZcdF2oWhMJf4mwAn9g+RtgEtPTj/2kyzYbABXbgu/G7cAWU8AeW9+YHBg9/IBQP4a0t9+JRHAxewizfw3B4htgkNjPyw/YGTlAS62vLFjgFSoZ+s6xYsAYAbgV34t397i6ivEdA7wihIqBxDFVtCa3IhSa/PMAPw1Jc7zWkAU7goA5vgCoLG6XDFzAbgVOtrvzgM07xdnSy5sc2heR3Bp58rPfDkdDzcVioV/CyAvofjm/rva3gM94IRVAMiYTUD71zkA8r4AjhY3U2wLrztlwvpPOtBX+GsM3e1i+zYG6JLldtGcrRg54BrAAUDmZYJrtOjGt6uk0IgA9/LTEheTAS9BLHLiANcoCQDcOGyDWx8uY8nSy4ALgGjhsd1kA+oG0Ht/JnBA0nkU9oZvbATwHGd4d0USIBMDwcKVzucCfk2wedEGR626L3hgoC++/u0Ev+2df3fOzQIgqzcqHEFucETWBRQNJmwloL7QyPg5H4hshX9+3mGAUgkoy72XZ/OB+n4Alv5w2NEw8fY0oF097P1lpREwxukLxUK7SwcMEdv+XrSt/OPmIgNcNOWN3QQkQtfq7I5ejQHAExB7lvu7kX0B5cTCmgK4BgOAeR8gbuX4Dt+8iFIraMvZF7kAMh8xABScIygaCNK3o0QxPQHUsWtR3i498JK9O3j5OiAXRrwuHAZ8uyD/09VGPNxUKBaew11h3Z1d+PP4xJlAm8cA/Gl/6S3bKv0jnvH5XoiaLhYqcnQUUPBX4SnrB5OdW7iuTScgUMgif+Z2sT36aoBThTfEeFtxqRxFAKAQmpQ3rwJhQThUMECMhm6A1VYYKWfKwFQAwBYq6t1mxwFBwvjC9Xggti7ij3oNB2IACOuZ9JsBdOZOJYVFAzjAA6HCFNNfVqBFE/yZGxMD+KoBYQmq7aQWaCnNPWt51sHtSt4LyEch8U/PjqrfjIBCeKStVtE4x83euGzATxg4pS0AnuAAwPYLgJfFpm8lnX3hH8bBVlRKw/wuVwHgkhZoKQGSP1M966CDoz+hh3iAVL8ju3sdIOcC4NJACgAJZwn+7ZGwnxtXPlVYQMkK1X7d3t5ylQMiHwDQve36tDsANJeALEXP3KGBGwEAlzIAn+gyRm2AwhMAtukBVTPHd3gXD9Qq3lOaK23/wIBN0ihAKoykXDkE+NexF1NXXMyuIsBkT7N3O3EdXrbX+XoCIgQV/sUGtK2F2fo+mio9iQ8OFYqF6PGhHLavsldE5g8pHwHcrIbAoU08ANi2/1yJWGg3vz7PjE7f2Pui6h/rAN9eFH6Y13zb3rk9p5Q+IuC08CQdveABmCvVpz4DgCP2ho9p7imAt6HKuLeRwagFgLSvkoAAH361x/OAZiSgPWaPE//2d4evAAC2oGhq83JakVjk6yFqEsgvzZwcKEz7pwCA7vsDAJrTX1ybGAAHqWgw/xaAUUj+RTqoLlCvHpBrA4DDSw1AQ9Gt44GjHGT0OoC2dU3z9W26Qwt4jXYBANsfiS1edFyyuByguSDi6ecBDBAqLA1wHUj/HIsYJIPycQVMheqc/b8P9x0BABEHxIiRMzX98d4OnhttJhDUTHR2q8/nnNDAsleDLh9oFIbtJzsPKZ/KZRBgOGH/kfTJZ4ftk2ZNAD4HgOXnnYO6cgDQuBH4BLunje6P0euEAe9LmUBsmWkfaS2AeACZ3wFo68g/BUJv7PESv5s0BH8j116W38es3yvt4gNTBg/g9LvpRWKhzShRzLYtgMtC7+LcFxmI+aiwS7K+2Ph1AE/h4g/+T7viIadif62UUSJ4f5xGRJZ9XX2+MBERvykSoqb7iIhfUtcfdg9OQ2Ji4mI3AMMSExMTE2+c2PRJ9wDA5Y0bRasBrGsiIO25j4go85PgemeILEmJ7wKom5ioJXNq4hwZ0OZoUjZRauISALicmE20zQ9Q/89CZNvfZU47QDU3LpcKkhIGAaJxiUkG0icm9gEwJjHJQEQpQ4Fa//JEdG2EWgZwI84kVXmD8fONIJ6oJ/5gO4kIeDz9L9nADCLK7gG0SyQiuvl5Q5nHEgMRUbIUgH1d4URA9KpQ8O2eUP1A36ufSCYi+kCEgAtEWW9rJACOxcVK/iWi/O4o8iRfCCBe/5HyySwioi0SyJYR8WsaSDjgU9vHko8c5TNZBLzHbwoNOEa0VCT60ERElDzBtd5Ox+UyvskB0wSfw20aIECoIVsToDWdbytZaiUi7UigXjwRUdbC1ir19AIiog3ewHw+52117EVHhvWjgDaXjT3dfyYiWicGugnOj5daAaOMF0LqH3WULH8wEHOFiCjtx+ZK12+1QvBKFSQfmsi0ICDG7lRpnucKn6U8EVm2DPaQDLlKRGR6lwOmlPlGjWmaDAFbiFLGSAHMc1wPOc2AQjd2wf5cF/j+LtgfpJEOvUa5Y8VoeZqyv48GgKcF11X96JLF3BoE8RQdkfGv+hw6nC584NPdANhXKX8EIDNziGiKtqqP4oNCpZ8CWFpLynn1mfBiA5nXAruT7/n2MpHiue+nNVCN/abQ3bv8R4ZEYqnbM6WdjS/1kYvR9Llx/dTyJ/VEdNmFE8D3dDLcfsy9SBRRePw8EW0PkYrQ7NMv+3l8Zf1JJgIgTv1OWhhjIy2H/VC9jojI/JmXWN7zix+f9/H+URi68j1W5ao57CMWDfy8n1o+bp4P5/OCS8gWIiJKelzGBb/6vzdbyEWKnvZ1EmdE4HrZkw0H1NuFw7wXJZI+g0RthKUJWS/KubrvvREgbX6+iwhdu0gnEhGltgMaFL4OHcR4baCsn/2RW6MRiUd/2ELsN+8tKSInyjokOszn91K0meATfIWI9K8ruSaTv3rvCXdJzL4KilUwCgiyZ3CFK7i37OFn3Dj/D+orVgi/bK8rONmIL97v5iaSRm8Sbr5trAQtPoyRdMtxbHlfKBc0tq7LDBMR0S8cpF/YbX3tgqavKsI2O05mflHOuY2c+W5HF5Gsxb5Cr2jtZDWneuzTJxQtiq7G/6QSi/pO+2SwPydxmymstdCNA/z/KWsy9XEJwie+GCQGwDmuNboVDTQu5UHPz1OJRP2mfTLYj5O4zdITkXGmm0RUWyENUAPcN46Kafs7RCxqPW1SU7HE+7PiDzVcUoJrbz/OaSTCxLayMQ+/v3flLtvpWw/cMFgVvq0HBRYG8f/+G6+zquoMbf/7iwTvDABHZ5RJpvD0a9S63BzX0S2n8kxiVdRj7eQAUqfwYg4g3jKiz/Wv8iTgQLyt3Vi8ni0RAUSWtuMA5P+754rBpg4f0UJi2LojzQL32XuWiUQcQDbL5Kb7f5CKOYBsovHNAYAubjiaZZL6tB8mmXZKIpaIvabWQVVJn3c0x+wW/VRb2rEwweYzrpfQH83fuDFJb5WoPBr0bGl3DbSOPxU6097l2v6JbfB4+0Bk+sLtWkXsa4LzAnRr1mbq5AGPD3S99fN+retjEzkA/LwlLq8MsM9gZ84+kKfpMNY+fUenF8fnQdPi6Sh+2aoUUdSbFew9v3R1qrTe2KYcAOOB1Vd0Rs41tPOQivwhaMO3xqGjhYZ72luXoz+w5w67F161hQ7vV+hksHf1Ja1FpNREdOxW2Hw2LVuTTr59nnGrwPTBedesmmFDVABw9e2kZtPtvqim1cuyRKEvd6xg6tCw4+/rOotYqanXpWNxro2711zU855dR5b4YuPFP47nmCB3DW77uJ+9NFu+0g16pVxZc1dtyDGow/RrLIg+5/iq/FerNa+X6U7F/3EixwS5a0ibvvbH98rmq6lBzdtGmiA+UOiOdmhucTGB68sPZxqlau9OvcOLy2d7e7/fB/ZJM4qbc9bg8/grD//uN7db30F6nUXtIikb5OLG4ddCsXAas84gcVHdSQoAZNDZXNXOx7fmG+RuMtiybRKpRCK9m1tEhmyjh0YMwJpi9S3OA2UUWKSuHiVGzk3JXoVvkC2dAotPZOepfEs8Q9n5Si85AMrId/e0bwF3U+FXlElbTo6HZ3GWqSCHPN0AQJcu8q/In4y0GTKfopN5BTqxu0clS2T4FGtw4ayKNs23uCNtyCxZSCA7zyxy0ZQaytRlklclPW9LusXb7mdAOXkhkhLpxH6VTYBn5ZvFLpoyXtmUWcB7epYO02YboXR3La5SPtUcUm6OiDgYc3RuivG/EaZ8UcE1bTdVPuWejnL2AQBrBgLeCUVPboliAoAxUy9zc5OUMe7uUWTEkqXzdnvYnSxwe7GohDsXCwajGsiYdKTrNzIAZ0echs/aNlU2ZIFd4EYvAIYtq+ly1TgPf9uIwShF3pAl8XMOALD+dRaSp2KqaqdgipffbwCAjM2AaERNl6vmYWLB+I9xOF6Y5cWxn3l0GF/lT07OmVmQ8zEAmBZnAm161nS5ah4mFoz/ID1igROjktFlTr2qmuA3QNiDg3b8aETE9Pv0oc+HiSpXwRe2EwD0n6JVNyY4jAeIJv5pkdNcDH++nSF78Rtllc2IPAHfH3iY/jdTx4X8zL6sdBcDnLVtHAeA+Jc+uGcf9GEw7gHnJ8YZfLONfpGjet52g6ZKuPj+8Sylpy1T5F639zD/uzD0n6HKYrFNJBIBRLbgyP/ApBDjv0T+0Zu5cq86De50lr4M+uO3cswid3c/+0Yljzx3MXXKYDyw0D36C/bwb0JxD2FiwWAwnIINTjIYDKdgYsFgMJyCiQWDwXAKJhYMBsMpmFgwGAynYGLBYDCcgokFg8FwCiYWDAbDKZhYMBgMp2BiwWAwnIKJBYPBcAomFgwGwymYWDAYDKdgYsFgMJyCiQWDwXAKJhYMBsMpmFgwGAynYGLBYDCcgokFg8FwCiYWDAbDKZhYMBgMp2BiwWAwnIKJBYPBcAomFgwGwymYWNwFVPEXmmx8NWbDxr4UxagG2Ifk74LrZ3vLHYVnHU7UdY6ttmykrjEFNqojrenaYPzXYS2Lu+DkD1oHodaFT8wwN/Grvmy4NPFZPmyauaZrg/Ff5/62LPbutZX4JfMNbqbhqu9Ds4vOFeQX+E6tc98uYDU56GxY57wfuiW42goJwLVNmwGTZlz4617X7NY0+4HMu4kH+6vCuL9icX6Z1ZRiBPw1AGzGbJ26+bAudaqr67PtUKoBMfpquloh134wLalWrQAA9St712x67N7atC7Pjb+IiIYyiz4nKXp0d7fqLhTjAeP+vrj9W9L1Dy4CowYAsGqTT/21e2+zV4eqqqdsH2Z8vbb6h/5yroU1u1sb5usevneWIjLk/Jl7LBaSRfTlR4r3RohgST86a+Sgr93vrX3Gw8b9FYuAAKhUAApfnyHPT9ly7I2Ud6unbPXrb91grZ5LlcBmu+uXiv/1U8XmWneURCZB5j0vCn/d7N9CBEiDAizjfq075Z5fgPFQUb1dUUWj+c0pb+qf1TWv+JB2tM1bb17aeodpONgqPGczFuTl5eXlae/AHgCkXSXfugAAUbinbUNeTdcLo2ap7qnToEUdcmxjIu66of6fRtrjgnv7e2Yt/8j5hGwDALh+43pHKZNuoKN9RtZohjGf9UMebardzyK6/2IU/PijsqYL/iAjfqa1KuIe2bJsnHvFp1GwGgDc7/Bu30pEN/thYiY8PGu6Xhg1S/U7ZfVfDDoUX30uSw8jLo3ulSXj/2a2XtFYBGFa9c4mV22njOJOwqHhSAEGqmu6Whg1y92IBX/x0M6bVvh06NpAJoSknT94NlsZ26uRWj9J/a7jv0QRCiOSBLGw3jqy65IJmjZdmioA26ZtOq1Wt8N8befJZGuD7u3dKOXYjmRjYMseQSIAsN7YcjTRZJGGt2lfVwkAJ37TabW6TaLEPUeT+ODubb3tL0PBhWNHs2R+zdrWsKNS+jUbIGmotiQmZfIBURoAgDXx2g1DQHjdoh5B1uVUpVeI7PKZjNDOQUDiLR6AJNql2I7x+rVEae3aQWIAttMGiIKDkm5lSTzraW6XA+OXi78cW/HppL36+k0V+ovXchWNoznz9StZlgaNi+aqrEfQ0f4jfp308RdrtjIZNc5diIV23m/nWwwOLNjzftjYCQBg3Tp3X37LVp5Xhzw//vefelfwpso9k1FwzSoBsGLOkdARkabD3859drIX+Ct7LuoB04pfakdFzd+ydOSMkzPNzSK3z1/cc04wAOz/YF/42Dr6+GW/R4x6TQkgZfe1XIDf+51rTN2Vaxe/OE2QpxPfb8vp1dkte81P1mpcoVFI8SX5pV+YAcVPbX9dd6YAHi996ArA/NPK43qIgh8bHw0AsO37fnem2K+Zamc6RAOXS/Dlb1YA8rmDi+yk/7zyvA3K1i89qQSSB+ZA3L/tiuO5Iq/Bk2rfJjO//DRzSMVnM/4XIh89s8NsfT3fNd/MjvkjPtL/9IdvvVboOG44jt7C0ZV3Ml76hPUcH3moqhjfUqLLeRtR7hS4LCci259hEI26rrfmbQjr7YPHUoiI6EIsgPkl0l2NADDBQEQLPeF/ykRU8JlK8ZGZ+NybHwHY1mlTPm/7FVDs6DYzxUpXFJB8LFxQhICtRMZ/AJefiYh0N38EcL7lL1k2fq0Cqr+IiOhQc079WQZPtoxv3YGYM1Uu4W1Z3iG9fOBGtLQf8duf6tsrAB8NVKHp2GhEniYi4/MuaDZp1lCZ5LEEIiLaG4PgsaMDAP8pT4hqWYhWDu7bt7s3ZhRbfFaJbh+8GcN5/EBEurH9akHliuavPiOSTTcVxuGfwITyeYkLf8tEFbPh5bwrQY/3/yibp+2hPea8co1I5xNzsfD0Nk50kogoe250gz/y7l81Mh4SqiwW/J9ecPuNiIjiouCXQRQXDbS8SETE/yxDhWJxPQrACwVER0Xg5hIRUWo0Ig8TEa0C0OoXnogSAKif0xMRhQMdiYiMEzl4rici6gb4mImIaA+AxlN5IkpwAd4mIkp/AuiRQUREeU/XgFj8gOdL/Mp9ClJR+EaiZUHDc4msn0ldPyogosMe+JyIKPdpNEkiSuzIdbKm/HTJniq5e7FY8NPhs4SI+LeU0v1ERPQG4LmIJ/oZzTKKLvQy94S53D36wie3kuxb3lnKX1BxA61EdKgu2l4kIj44cGvh+Tfg8sxLLw3v5NZmmfX+VSLjoaHKngj5q7MQKLSkfWOQvwVYeR7iHnUBgOvUpJKmDA9AysH0Iw+XzgAAv8a4doqHMADn+hQHwBuA5X0lAPgClwFA3r9n9DNNAaA5kBEH2BNkv80BcBPZox3cClF7bwCARFb9LbXLi/yeKh1iifqtNzDsxBJ34PyflpFvuwBo+aVsvgVAyibFH4FA4Bteu8/5j6nrwGDc5y7vDQPAvf80P6lACFO/8ywHDJUmFnf1nvE/ubWsp0X+sScrm+20xNfjLunr/iQGkKvjXo0EkJMrKuyZ2jaix+TJk9+Z3KsgxwYGo8pjFrl7ALUXAMA9DOZTw/E7IO0gDDH6hh6pMCFvAuAhwc1TgK+9H9z8D+tZq/3Nbq8szFeduoVZFNyB2v+UG+IJAL4AcosMdncBADHs0VYZIbp/a8duQ8GWr7M+61QmcEwbkT3TdOyi5l1hzLBb7fiECCAtt159AFxEQGZcY4cmVxubDZACgMfQjeePdgUA1H1cCkCuzi52UG2/6KN3E4b4lEqaldb6csnfbqWXwoo6R2I7RvkAoKTsRk8CwAWrS6D99PWrXNsYMRBT54V3PMsI4G1I3dyyQU3dAsZ9o8pikZkG5KwSZtPiOVsGdJcAUbhwUqqoOKGlABAFSpGcC5j+1AAAzgJphQODQUUxw8vM9InCwownDx66mJYOoHjRR3jpWCcA7s58j+4dPY4ZRm90E5cO9Hq5qPlmPmNquFY4zOdwOgLwFucDAAwmOG4G0WEEhwmHDd1zTwpi4esPABCX+IMv6tXyp6lTWn1fv0RafcEHH5WqwPigkj/l4yXY5tEGAEwXjM8oAeCg1a9w0HQf7xkpBoDQeodn3ZFY8Oteb3qg+mufcZ+psljkEZC91j5w3k3SGZkEcE5MxefkAP5RIpjMQN4G++Yx3cVdC3NS/KqVeemQd+T39caw8H4Nd3xfMrhMtCwADrekqQZWn1z91+WPm5Wu1JbFueFzcPzlwh+iLADu9S78OlwK8+5bmlYOTRr0CLGLpo/CliMcSR0IS8Ksrf2HR/mXDJIrX2ld8rd7YOkkEtyMb+4HALrT4n4AYDhi62K/p7QHQYJK8TZk5d2J96aoTmzP6qt0RnVRZbHw4ghRq7yLAzQAyHj7hHt5ILIhoJIDtZcF3T5BIVkzF+SEvDU4QoQblUVzTQWq2sXOOtgsoKoVAgBunTr0GT1mUWln9pjiQ06ByEGFP1S9AXj3i38rtRO/Z65tuuOqkEiQxgtNk2wTZ9cdB85VN5+N/3B0mdlNjZfLsMozvIUifAGg4ExoBABcvogB9lM55wvFIv0GuDvbh6vLWq+7qUbGg0mVxcIz7AZ0OSXEwq3WdfApt/VSNi8GxMMDgBCv60g33cEVl/5gkL31suJ20RpdBhVUsVCz570x6e62pxP1GflpGbHwKD6URnI5UwqdnsQcAFs+ZU/3oUzR66McG5SFISlTWK9+VSut2K9i6cH2L5T1hPCMXvlR5cXZJK3nBgBnM7qLAdC5q02jcd3dE8DlDFGU0JxIvQp3wfTFXVauTWz2xsSgIUoAKX/Hh3WIlQIAf/wA1zHotystRogz/s0B17yl/Qq5G4+69motAa1Ok/TR/HM1YBBbYfKwUmWx0HRKoIwr9uF72w+Rfbh+35PtVAcAgKXCFoblsziIOj7PAaGxx5Byxf70W9dJHxPf5oqrDFCOUABApVrQ72+ev2A/vtPdLPwt7ne9ULXrJ6cqPCeODUxaMlYMAPzGvz8KA3Tngj+YdwP1P+hfUfF7LIzbPowDYF6T6t2mIst0mg8rtzuNuM+ipS9W5uKdf8Q1hgOAf6kNB8C4Sz9OYhvzej8A8VmSlkLam6kI5gCbiPvxF17f7uXJeZxx1yLwB15Iktkw6QMJoJvxHZEVHPdT28g97+SQKfSacIVrY/fI+K8mvafIGGU29j6ZKzUu+DPkbquYUTNU+d1wfSYEmQcEUbCteuck8EI4rFuyAIB2H3aciFJmzoKs12opAG5CKLDYPvd3+p1Dt3W2TAZEMgAw7+Iq0YFubTn+pCAnGcl3qBcvn3npdpJ1W6QwVHyy+ePiz5bmA8DR9xafBABO+uzRy5ePP1nhdR9vmfPTMQD8X6toVIUtC95YsgVTSIenPjtSWb2e1LvGAAD/r6YBB0C32/cJnLJ1A2CJL5C2AADQFcAfoKWp+HDDr4rjbzeaN6ejD7Cth9sPh9b2//IXABt/eGLrmj7804tHBaD3qnW/xAjDtsgaceXTfeufnfWu0XfXV96bas/bPv70prutYUYNUXV37w7vv2H4pfZzYkD/56etnwOiJn+QvX/pqzJgxwe3HCSggsuH1xw2qF6cKDzW0YvGXPs78k13wLx1muap2zb/e/4E/crnRTD8mFb7Ks60qWAUM+Cd8QlH1g6TACkfHQDysgEcuwZZe+/kYymRrVQACrbe8GnYWAwA1nNn1U2kW1PadJRm7zNCGhtm/0uc/+81t071OFiOJEliffYl+/R0ctS0xF/y1CNG3U2cWQFo2ggTNG5vX9r17pbetbhjv5/v3g2AS6P9b7RWiTi1V137UppTV3jkpOL0CiC8iQxQLxy8Z/TIZqZ/lyY9ORHA7rRLSP7Lu6P2WJ6Z1vs1qF+o9w50X/xh2ltftq04rycMDcMB4PrlxgEAYE3r4GLeNEAFIOcs1QoXYrkAnsCZ3/vAu1OqyNhxVqiprQ/SZ0i+b8tFhZyd9rQLFgW/3QjKw3ELBomhboVkD/sDMOfc56NlaJS2rF/XJlaF/6J68P7mlpVtKf+QUnV/LsuR+lA2/2j2O42UA7OIiMyr3aAYvGTVcNeuMYIH5+yIsEAZAK+wsLCwAE83Obguuw2FBvjTnUTSmEnz3m/rEn3aRqbpYd4AvMK+od1RoQCUYYMzsvqHyQEurPEuShwqgdf4f5b0ahQ/DlD69KKVYX4ANGET8jIahIgAeVj3s0TWw+FwG71y9ds+daMBkVvwP8YWSqVq+rJaKrn7Tzai41EqmcLnMx0R2SZolCpvP4W08UlarlIqVW8ahbxdb62SyWv9YaGLrZWqPg3VClVLQ7kacOjBuR+x9iPb+yqlUgypUqn0XlB4Ov9FMadwcZGh1XkiIsMHUpFCqVSpXT2HCr6mQSqlUiGCVKlUxhwiIqLDMZC7ukjEw5KJKN5FKYFYqf78fbWSg0L12C0iIrL2wxuOblLSQJ9v9RXdQfOL3PtERPQThuQQEWU2ftl8aHQyaQ+tHadAnRW7DERE2zR4hSztfuKJKEUVtJUXyhnWeMXKlSv/bCY5S9Sk3VWii2ENePtVu3gJB41rXyEiWi3/kuhoyGAiysRbxnvlUcioXu5C5CUtjqxbd3ElpFGf9JIDgPTJbgu3XPxCUuf3hi8JUVTeVhRP10k0vk27NSj+A8g12rJ57dlNNnnY7BESgHMLlUvENqvJBfJAPkrCW83eIpF3rUgpbBaZHEG/DN5wdscOl64Lgt/33ZcLb6iCFU0kvNXkIRIF+DUQw2r2lQDilpd+X3tkn8h/yrDvebFIJJLLF106//3i1Oavi2eZeO7ACNPk3hk/zAh/Bvyncwa+lPXp5e/Trnqiz2q9fnKW0Gq/1IN/u/etb17V9Kkz+9agTXWmN/r1jwXj77CCuBbNC3cL9i+aEnH96ZnFZy0i7yee8wbAfzfDo1aglLcUZBesPzyvN4CBR4vmcloIEyQtty7YUCAKeG6QEkBQj0QC4No+s4UWgLhd5eOFgT/P+m5O7zYBagCQNijdfDOpI4XZEnO9HhoA0Lyz9ONrbwTg/DStvAtMs20LGgBoO3nBsc3bOowW2kxe9YX/U3TprwuX0AM95u/1sK3JGlJmgKQgXeMFAOHmZOKAENzpKnnGA8Vdik1BclJ+yd/WrJtZVkroUrQ25HYYUm/m2py+nC4lyam/S7bcxHQL8ZlJ6bk6CxHR7jAMTiDTvgzKHem1mYiuNW9PlFa71i2itW5f8sK6itwIYTmK/g3lchvRhdbR+USE0D1EW+Ujy13lNi2LCslLTLcvtjjuVv8PAxERn3vmY//6Fa7kMKakV15JFbUsiPgTM4d3bBwVFRUV1bGs/ZSr9ptwxt5ssl4/ml3ehOXwgu82CjlOUbXSCYHbgyL+2bJly5Ytu01E6zmfpwf49061JyhsWdiahJ0hIloon0F0NGQiEWWxlsVDy912H11cSv8We97hfkqK286FlkTl5MbgInd3AFzJ2X7FjFDI2gFZhyK5rYDRf5tFmm3yCgICXdLL+BGkn6z/pAiI7DLrdHsArRoCrlzuXVZVMW5F8xa/G54cLAUAzj2mduL8fwdXkELu75RhR3CxjfPzTTYAkJb1bC20qihs+IjDwx2YkLRsWcKefSi2ceRh40AAS36fH4qjjbpfUUx7rOyXlUR9//dPlAS5813ZPor/AR6dsaZY+4IRbYKhHwCAywgM8Ug91IKOpJd9lLPTm0oBiENlJ9oD8JcDdz4P6wxJ8tpFMqUKkdy4LyUXaTT3yJLFbACvs3JKDvCa1X58ziDJ3g8zecDdNKgxILJIOMBqJr2NdOBUwNRVs3yH5rx7Yng3GAy8RS/l9bDoxY/OU/ef4tG5bYUrm6SuDSYAADQBUPf49sW+easHdCsT18U9ziYG+FtmQWHupKMtl1ucj9xh5drWwtJd0P7NorbOpyyD1Vodt/KHL0yG47W54HW1ADRb9+Vbk1S6ut+GA+FXunqJRH7Rw9qpsfLdPF5vC0bAMRVkv3309jtWt9HTOW3bG7qf/3r71N/46c8fB91tRhg1wf14wpK+LrgCxE1Tv/cgOf0Wznz6tNlftyXA797cXY6jYZ2OuL01zLtMXL86f+3sDtw64Nbijq+j8ruVHOhs5Kf/3pTep2ttH1t6/PZ/4ke1cjZdOZIyUQ1LbTu780DRauMeDY7cEgU0jgCOf9h+gBuZ0/e9/PlTombTBecZlRRA059OJigjWioge08LSJtEtyOIG1c5A4wa5T6Mg5wQS1Xubiqp+GpNj8gUszvsVfsRvykoYLmJzrXwNBF1ikzIziveTKpwgJPfpqm7w1bwjOR7nojwmp7ooGJgOaMOBzjzx4iGmclZbg6WSD38ggJ93cXKNzKcTlYWy7fKRtlVTl11bMKw60tBcTYi3pw6ql/5nbl4vgYyxrgP3A+xsNnfFdOD8pRYnvF2Fym8fQYJ2fsjQukdpgj5hcg6DerwOvX7zLphI1oQ6O0llnv5DEshogVh6hCFz4R8Sh7gDYX/T+94cbKQDWXs/tnR0eud9Kzf8AM3tc7mbdfgyDD/gPD6Y6u8pZcp6cKkoP41ue/dgLAknohIO7GF4W5tMR5YuOr/GGj1Y/vlIgCgzivC7xtrrnHB7ZtL8e+YsFg5b844Kv+pLfZtEBwcIoe6Aziz9ZZHs65q5C6/CogeyzpEkDxdZof+49vGuTi4nGnnwSzPx53vUmSmZ0h8fau+vurW8kRFpw41tYcHAKwZ3+apuq7GW7v/HDnlrv3lGQ8qj4RYlMfCSQDkv3ZhVbAYNu2NpzrPLrdFxO29ki1mleOhT15rcKm+r2yY8xXKmn1Frf98cstDYcnB+DEP0jAV497yiIqFQMpLPos5AKD+tJg95XeD9dCRW54N+97d+n7Gg82jM3XqAK9W387s6aMwpG/cNUVT05l5uJG0v3cfZ2U8oDzSLQukff+bNNSl4Caee9X77q0xGP9pHm2xgCFl75mUoMZtg2pq104G46HhERcLBoPhLHe9ixyDwXg0YGLBYDCcgokFg8FwCiYWDAbDKZhYMBgMp2BiwWAwnIKJBYPBcAomFgwGwymYWDAYDKdgYsFgMJyCiQWDwXAKJhYMBsMpmFgwGAynYGLBYDCcgokFg8FwCiYWDAbDKZhYMBgMp2BiwWAwnIKJBYPBcAomFgwGwymYWDAYDKdgYsFgMJyCiQWDwXAKJhYMBsMpmFgwGAynYGLBYDCcgokFg8FwCiYWDAbDKZhYMBgMp2BiwWAwnIKJBYPBcAomFozSXG3GcRzHicrClcblR76mc8qoZiQ1nQHGA4Y68CQB8udUZcLJZrUY9AXZaZkWANBtHeJb01llVC9MLBil8R13Ihng607iypwgm81sNOhyU0/sPmQB9sQxsXjEEE+r6RwwHiy4OoadAH8+tlbZEyKJXO3uExLV5flB6ZfIKOtX01llVC8c1XQOGA8a5qfWEtD755CKo9CuL/eJ4gJrOqeMaoW1LBhlEbc5mATcRM+Ko3C1eomPGHrVdE4Z1QoTC0Y53P12aWE7VadhJXHUrWwLhrnXdE4Z1QnrhjDKY3n/GyvgtjeGqyQSPdN0EuesQa3Jml4QoHGXg7QXY8U1XcDqIqNwflkiVd3PuQSdVuJ1/0vDxILhgLRndgDc4/OCKouU8N1UD2eMUfLJo3suZ4iU5uCBw6Mvf7H6hmdNl6+a4JvmCgdij6C2bZup7spYZcydWX/z/S8OEwuGIy4+dg1QTXlbXkkc/qaf0glTtOan45lenbuFyE0HFoW8suho1ClnGyQPFMmc/53mm/fJ9mqpBijvxg1b+MApPvcrbzOnxJyphiogBsMBG5QAXA7evaH8gTIO3c+YeCKyrPSXAhNqumxVwjbGf7ruTtN4ovVlk8lkMur2tYa4dd79ytwMxFRDFTB3b4ZDOo2VAdpnb9ylGT5u0N9mr2+3xsg4AJInn7ZB1KWmy1YlRO89vazBZ2dMd5iMk8pkMplc1W7fF5pD/ZJruhR3VwU1nQHGg4nL2NYArk7KuDsz11/fAb+PXylsv4tGSOEfWdNlqxph/1sxbsuIt3cYqpZcPP4N1eHZ2pouxd3AxILhmDozFQD+WWS5GyM0ZaeN6/tC8chHjBLRTo2KPoCIGk784539I547ULXkLuNbm5ZdqOlC3FUF1HQGGA8oXOu5UsDw/eG7sMF/vsoG1aQSswCScERrarpoVUYc/Myx765173tIX5XUmg9FN/8umlAgJ6cW+AdndS9bSMaoiOEHf7Eg6YNV3s5F51Ov20JCxQCu36gdygHA2e8ATKlfMpZIFaUo+mG+lamXeNaVAQDiU5V1PQHDtTRoaj24rY/B3TesfD72qVYB5adGbFcQ5KK/lqJ3r+/vKGnHJidWfSoGALp8IQ0hjYI4AHQ52b++5VqiziUiFOAv3TS4RATbPVHSz6XkioKaBgnXSr/gEqXOuJopCYwsrMP8uHSxf4RbNZW9GgZRGQ8pcW0BcM8anYu9rWfbiHa/24gOtgnqk0VEZJwoAXxyS8X6efqlwkPrppGto9rExk5KICJa2DoqcsB+OvxCqzb1op7YWdNlr4ycTWOCenyfWS48q3nz3VtHNPZzDepzhIiIbJ5oc6NEhKkQnyMi0s5p6Qp49trFE5F5SvAb2R83D3AL7LCCT5vYzNctoMs6nogoZ17PQCng3mOrkHxdcI/4Zb3raLxjPrTa79CwCHfPBkO3fFEtsyFMLBgVwq91AyD52qnI5/1HJvWFexLxvQDuDyKic7EAhpeOZjXz9qOCISrRk+dz05+RvKEn+lfx3CY/rtdXmh4nci/X4jwu13ThK60Y483RHuE/6ssEpwIt1fI6wQDndYmovFj8A8wnIvP/XFDntXGhXJ2bRGR6GcP7q5r3CQKCVvQTN+vhBS4gn4jobFNETJg7vS6nPklERMsR/awiuFdDQPoLERHFh3KQNOzmo67FxIJR07wrARCxh799zFT/pnGWBsBysjwG4D0iorVugGSZ4/j8xc5QTDESUZ40No30g6TnjweCU71lICroD8yq6aLfBtvpkf71f7OUrgNAMeAy0a6mEgwzUXmxOA58QET7PBWv5RPljpYNsRKZXobc91cLZY2VijyCNhIZRkrwIxHRjQkbrER0phm65hERLYdINkJH9JcfYixEpBvBKQfHEWW9oGBiwahpdEMBcH3TbhuRn8Z9wh8WQbSH6FBLYAYRWacBCD/pOEHGMxKu+w0iouvS2DTaW6sdv0ID8RgzEeX3BsbVdNFvR976NqqXSrctUoERWiLijzZG7UNUXiwucJhAZO7IPWckIrrSRnqGyPQy8JqJiK4FQTyTiCilIXoTEZmFDqD1Q6nfFiKi5UBbLREZJgI3iWhHKEZkEBHpejOnLEZNo5rWFKCtX902YvYu0dPcQh6RTYBWC0IQC8B6EUDtChY4bf3bKn06FEDBG9Y2LohLGoGzWtQeKQVgTQDum2f0PWLDM6Pkv36qKBvcUQ2Aix0hSTzoIFE+wQc4sd/nWTkA1OrIbxVOjJIBCPNGSBcAUNXDLQCQClPO4oYy3U27haFqAPJIMTIA8/ZEyYfeAKCqHtcVNhvCqIz6k8Znw/xlm/63WRbh9b2tTtI2oK8SQO1GmbEAKB1AsAYAoN94TSqTSUVmkzGkrxqgLw2QdzXyxt0fn2/2igoDG7TOu2RFw0gASL8IxDqbw52fWmI+r+Jaefr10Du1qpDMeODds01/6+7glFBN4iEfGJPMsnJnbwC1gH9tLoeuAgCyROcBAPIYABCpEOhlPzCWTKYRW+xztZIGAMDJxTYzYDrJt4+oWsGrBhMLRmVw/Q9/B+DDLrd7HRsCu7Pg3lkCwHq9mQoAnwdwPoKTReLyS1SQbAW8faPbq4HzZwBMMKbnqn3fHhMOeHsj/Sok9TQAsIaHSwe73aSDXSpffK1X3Do6pYpiYZiW0+qOxYK/dei3i9FTeqkriRPkbkw3lBeL7VB2BRKQ8Lk9QJwLAChaoeZSduFe7s0MnfaIufC8uuR5ayoaVa3cVYSJBaNSVFOO74PoaSeWlxoPFaBBPQC4dXWADADnCojdBY+B2rMK+EPv5wAftfXxB7CNgBdacFKNX4CfPX3qFSibcAD434DehY4WO8cveaLSyz7WftaXVV06rZx59Y4XqiQu33h9wIQ26kojiT3TDLZyoTkb0cIPsKHpGBd7kOCPIS1KV3pYIG3Z7mupBUaOVzo6T1bcv0XvjmBiwagc/2UxuRMmym4fMTOO5+qFAsAql3ZSAKIAgOze4pLawHEL4DJCaARcBzChTqn0F/KgigWAoxeAVwpDTdb8yi/LuSpQVbihVumdpcj98SfziCU+t7ukJQ3q8q/WwmTxCxzgD2X3cGcudn7sUb7VwCaRZ0dbHZ0WuSC9SsXO/L5X26qkY2LBqBzDQu2gqXInIubcgjxGBkC/uEkMAEjb/WmzpRsLXyzrOR3QzP430ga4ltYKHCQERQDgl/Co18o0f/NKZeJ32ZdMC3YCka8rAeRsX5Var1tPdw6A5eK6/ZluLcaGAEDqvi2WlsOLx0TTf7kMv/HWnTsLOj+rAZ+6erM5pn8LFQDzpT+vBve+sirvtafF6zZa4f58YyFJ7o7lqbWfb6lG3Fyd1/BT243dBpXzXDXdWjvPOqCMxpXG3sbZqxXVKtv24I9/xbXtCKDrjFtJ4U5UqP6LvdELWwFIcTxgJIs8sMc+MHJnLuFrp19qVZXNyphYMCrF+NMnbT5yyvnaYoQ0GAB+T50cDACi1nXjcfhK4U6eyWcIKHxIGwCawoRXUlpLAToA9BABSN4J9JcnLcmTICchL4ey5YDUqATiP1/dNOjSymc/9gCw/BNTs/rnZ175kwNsLye0oLfOf+1aaFGbcCv1HLZfi764028IHX/3eGuPHT9PfU0F6x9T3KM2fevW8sLCJ1VXb/LZZwIEsUiYsbCN3/knJ73qkXP9ZPoafSPru/HflKmJYxv/cX3hyahKKyGXOACZcy0B5V7H0++me02oBaBtw/PLWtlfPK1Lxbb0u/G/VgCgdawF8rYrrq0fBAB0+Y7uabvRPas2C1pzE9WMhwDrcn+fw074ZBHR+YZwW01E8bEdsoQQ48cySEYWnv9FDUiX220l+UJpdyO/3KlxChFdFgM7iYh2BMBzAy1XzSWypiX+TzU7MTExi4jyxkpnXc9OeNdlJRFd82+xLT1/W5NpPNk+gefmxMRWUaeKsmLLSpoHVczGhD/HxpGxV9Dq5Ky4LiHbiM42DTuZfqFV8ObtJ3jSJSWukHwm5HS66rsbmZde91jJm1OfQr1VyZcGaGylisd/Vbv90mvmymogFWgQT0T699zwtI5K+Vno5zcUKxYKRf5b5faJiYgo5/3FRKaXESHEaYM+yUREBSNQh4gy6+BTIiLtaxLld0REy+G5V6hKGQ4S0eWWaLyfJ7L9qLojPwteZ7mD2MWwlgWjMuLfyd/n5CxmcOw5w4n+XM4XKafte2zK37vxq3VR5uwgEYj/7RWbiA8MtbeoAz99xTDrXRH4/N8mY5IGwAYb1B0AwEOOoOCcye2eAMS+0HAe9o1AL/w9dCLgPnztH4OBd8yTugHdTgqnPu8FxG4o7sCLPOEJbAxB6FBgy79f9hNDMyfqQCfJlYRJTeAz4TndkwBUKhT2NFJ/e/x1wOu9/fMGSv3U0qcHwRKemxxcqnzRs3vefoAjvtX3bRK+2A75VPvYY+Z6H4Cyz6xJ43wX9xbCeo//euq+tyOT1/+SPLkSW6qOVz9IHOl3cvaeCkZWIgaePN1/Ql/D7L+E33+cgvqlgNPrrncY6gbQzbln6vTsKQcA4/714j7Bc073eM099Y9USLp3Ee4DJcw7GfhiOzH0v19WPOm35Ert1ypp6jCxYFTC1ed1Pzjr8eA2If3o/MzgvZaVRd81lMxvtiRu3a42DdxS96Z2GXthcXjRDsBDUv/45Hxz64Uj+lYvPqUAkAnpGDEANBg6P3Ph/sgvy37CKDk9ezIArfYSYN4dWGKIjmsHQFJ2LffL9o8k7VTsTwZA0iSTRCpOIg7JirIDlLkJbwKAa4u/bWJAHgVwIpQeVeSc+krKGwlvZAPy6FmFvZXLrwEAp3Bt2np84fJbxTuyP7ZtAcSBQ4dUYkvxwtHz8+ZBXrv/PxXEmJDyZ9rUqdLa027OA2Beea0gMVW0QsP/zo/m8hd/7Bq47/f+M/yAnAn/hOBnY23R991bJ/5VYLt5pJMYAEzLPuKCjm4a+Z5L6uZL59bf8NL8PW9n7QozxMSCUTHXX4mbPNjp2M0WHDmXnj6gR4kBQPErvQ6fvJK+U+HXr2WroCe6GgIKz2im9Dpy45IopGOtaGHu9EWxYgQAQPZBi+PGF3qVc0rM4VNtABAVBVgt4hJjrhKHS7Rb2v9Pst3UAUD3WAliai9r3PLcD03qlYlrsggDhZICAiByRVVpMH3j0VuqmN6CLnCz7M5VIrVHvVrF75rn1J6H4/Pd6zZvqwAkTzeyu4lMSg1zBwD5863dAXDt5v6VKA+IahTQx9YaAJr9qBDqtvVsWy0AUP6v255b6pj2TQ/GeAGyuVn7pq6UTeie/3Md2FZM7TQxomDFtw3fAr79e/zzWPDDwMHnI9BoiSFvsj1bm17rMDky89effN8I/ya9xelRL/gu+fSvSRWXrkqdF8YjQfbz4qfz7yiFWae3lQniDTnpqek5Dta58watzlQ8HmIuHg8wFltZoF5KZJi4k2iz8rWsrKysrEwtEd86/JBgg8j2iTSBiMYHbi5pfAW22Y++kH2XmZWVlZWlJ0pqBxd/15CtheZ32McsLvmNIyLK7N7IQjTS7R8iy0Rcv9P6SgUWEG/IK3BiSMCqzdPePpohN7/yDQJ4Q16BtfjnpkB8biRbroVudK6VSUS3ukcSWWvVvUJ0Mro3CbWd1bOdlYgo83HVFSJK6eWSRqRFmySibRhd8cVYy4JREZZ5f7abr76jJNLynWtOUZFTAlf6RImkJVoNbvIUor9/8O6M6M6/DmijROrE9G3gXh2zMNwPujFnN5b5Iuuli+3sIyaF840j5y/pFimlzCc6fqxIz/3c90atgeVmd7zaLxkVLTVt2TvxrhdLVVzeUoidqtjb2ip3Na835BC5A1lXwhYDMGuvGJS8VXjNJSg9B5uS2L4OAP+m20/2AtDEA5DBXPHFmFgwKoBf8mWLxXemFfeBqOB5LvgxsCMQ/Gby0880se7Z9AqA4QdXZPZQHVnd3+3q7uP88oiYkxf0m/MHc9pOuR9OkubtST+Gf66LmsaIAO8v3hn6VLhuzcWXJPDzXjsykvvXp4EfgE3JiOePLUT9NiKPV+P7jAuK/7nDC6LEHZcsW60d15zDnzEdSvRH6MDZsjOYXFCfO/Tpuv+0tTuy6HOsywEA7c1K6eD5C16g35LeLhNXp9cAANRcKgBobut7cadNLcajwjKPqN22yiLwOab7nwvL6hi5a9uNFiKynBnnp1JFz8wkIsr4oYFE5TflBv3mIoGsyeJ6Yk5a30rGJ71GZVNce7kEUrnL52YiIv2ugWqVe+ySXKLzsVBqXDWhndYRUQ+FXAqxXDHWTGQ6/KSfKuTVOCtt9hJD1i7OVwx5t6slSzuvc7sydJhsKJXXVGBB9d6jsmwKfM1+dDKsTXx8fHx8/HUimg3Xxo29xhXuWVbYDbnUoraZiEwvcoeItHjXRLQHz1dsnYkFwzH7wmWrKo+RO/R6dWTElptfOLDBm1MMtsIftqxkM0/E22w2m034l4j4m4tyiGwCRelMaUaeiPKfC9puttkyVjeTnixMWRiLN+VbeSoMpUJ7xfAOKJ3TB0Es3rQf5T4rWkVE1i/DdUTD6i4d8+aOorGNQrEwPsMtIKKDEaEmp8SCdUMYDrn4QfaXgyqNYf0gKLQ6ciIqXlLKSUtshCsSxiY4oR9e2BvncjhVuU3rOZkwm1uw7/0uHOD9ZP0WG5sUpiyKIytpr/zYxe2/XSjrhsDbRrp/0Jncs6bE3fCMAeA+4dILx7rLj88OlAMxO3UjRNxZryARkBVny8827ha7NJTLp5x8L6dV2gzdcpkxLh0399XTnkbqvoq/1VCzSsh4QMke6DKt0j4ImRZo9tZ0Lh2xaHPF51IajtUREZmXy2fcj2ubzba7N1L1q/dUKziJ2qU/ERHxR18NdPUIeOY4kfUTyLx8fCK6fp1NtN5XrRKL1OpWN4nowLP+nu49VlvoRicVpJofX1FD4v1vRRdgH0ZmOMA4Yt1zMyv91rll0YchBx+44T1g69bpFa/btsz5InhII0Xipu211/jdgdGHA0oQtshRhwm/danpUg8vdw4rxnV73QOm6yv+efctaUGSME4rD5UCyMvI9NR4iWFJNACcrymPIAquyImTiQWjPMZPZrX+I7iSCNac777T/TqipvPpgHXdKpvAsS77MsVCErd+M2p8mqf64F/cdl3oYr1yc2HAXRhiYxaMcth+X9BgTiVaoT93cME5hDxZ0/l0ROU75UhGPHUyxexdN/j2AxD/HXip6Fp9AMjOsd7V582YWDDKsetjj/kNKzhnu3Xp1L5LN0z2vWMfOmStajoH1Y5k+Kbn+7bwyzu36ej0u9oHmXVDGGWJb13Qt6WDj/NZdDlpiTfMvM0GAC5bqrTbEqP6ofhX93Mc8WFfPFmVPW+KYGLBKA1devaYM/F6LK7JaULGHWGNP5fsWbflXQ5Is24IozS5/zvtTDRZB19nojEeCCQNG969EdayYJTBdC7TmWdCGsUaFo8aTCwYDIZTsM8XMhgMp2BiwWAwnIKJBYPBcAomFgwGwymYWDAYDKdgYsFgMJyCOWUx7hibESInPqvO+I/BWhaMcthuc35nu5aP5TtlifFfgokFoywrx6VVHiHkWdmupJrOJaPaYWLBKMva369UHqHem1G3bX0w/nuwMQtGKSzZvJYyUsC5qgGA8vNsLu7CPkuw5uhsUnd3QCwCtPm8e9U/88d4CGFiwSjF7pnWC8bp7hAPHCUHaMdvp8y1uz3vAQA3Vu66aXBrOSEKAHZdOGdpMi76Udpx6pGHiQWjFEHNzCk5dYMgqSMGsOBTyaDAbdMvzgWQ+Pa6js+5zf0lsj4HYLp3X1pgma26y8sxHiKYWDBKETUDKUnjOwg/zr3ntrYhXhr307PtgA1/Tf4CiPmsFQcAAevCzKn79UwsHiHYACejYlbkvaRJTMxr5bISwOx2EwC03dgOADAuDCKfDGtN55BRjbCWBaNCDNcsa3cAyDFeAXIvP6Ypca4JANFd7RXNeNhgYsGoEJsFdTQA0LoXIIet5EZJrP/x6MHEglEWEQg4Mnt6bXWkpOkbEsCa4AIoo09mBQO4JfNhfddHE3bfGWUJt17ljXN3a8E9U//7lQUwb2j3MYAXT36dQHS65yeGms4go2Zge3AyynKiU0DbnN1D/ucO7Hw9o1FE6gnd2rZA+tRl9evyZzJmDzk9e/eNxzu2m3/42uPRk91qOruM6oKJBaMcu1+94PLq+24AkPvxonz3Xv8LAQB+6bQbXKM5bfHXcCO4Hk+/agCabfCv6dwyqgsmFozykFZd1D+15GuKPmNFBeKH8puFjHsCEwsGg+EUbICTwWA4BRMLBoPhFEwsGAyGUzCxYDAYTsHEgsFgOAUTCwaD4RRMLBgMhlMwsWAwGE7BxILBYDgFEwsGg+EUTCwYDIZTMLFgMBhOwcSCwWA4BRMLBoPhFEwsGAyGUzCxYDAYTsHEgsFgOAUTCwaD4RRMLBgMhlMwsWAwGE7BxILBYDgFEwsGg+EUTCwYDIZT/B+5WUBY2NMk2wAAAABJRU5ErkJggg==)

Any node or declaration renders; `model =` supplies the index aliases.
[`as_latex()`](https://optimal2050.github.io/multimod/r/reference/as_latex.html)
returns the source, `write_latex(toy, file = )` typesets the whole
model.

Write and run generated code

[`write_gmpl`](https://optimal2050.github.io/multimod/r/reference/write_gmpl.html)`(model, file, model_dir, INF, …)`

`model.mod`, `data.dat`; `Inf` is written as `INF`, 1e20.

[`write_jump`](https://optimal2050.github.io/multimod/r/reference/write_jump.html)`(model, model_dir, data_mode, …)`

`model.jl`; `data.jl` reads the workspace at run time.

[`write_pyomo`](https://optimal2050.github.io/multimod/r/reference/write_pyomo.html)`(model, model_dir, export_vars, …)`

An `AbstractModel`: `model.py`, `data.py`.

[`write_gams`](https://optimal2050.github.io/multimod/r/reference/write_gams.html)`(model, file, …)`

Readable, not yet runnable without edits.

``` r
ws <- tempfile("toy-")
dir.create(ws)
write_gmpl(toy, model_dir = ws)
gl <- solve_gmpl(toy, ws, verbose = FALSE)
gl$objective
```

``` out
[1] 198000
```

``` r
write_jump(toy, model_dir = ws)
jl <- solve_jump(toy, ws)
write_pyomo(toy, model_dir = ws,
  export_vars = TRUE)
py <- solve_pyomo(toy, ws,
  solver = "highs", load_results = TRUE)
```

Run as `glpsol`, `julia model.jl`, `python model.py` in
`solvers/<backend>/`. Each result: `success`, `objective`, `status`,
`$model`; `timeout =` stops a run.
[`solve_glpk()`](https://optimal2050.github.io/multimod/r/reference/solve_glpk.html)
runs `glpsol` on any model and data file.

``` r
<model_dir>/
  model.rds  metadata.json  format.txt
  sets/  mappings/  parameters/<name>/
  solvers/gmpl/   model.mod  data.dat
  solvers/jump/   model.jl   data.jl
  solvers/pyomo/  model.py   data.py
  variables/      loaded solutions
```

The workspace: a writer given an empty `model_dir` saves it first;
without `file` or `model_dir` it returns the code.

Read the solution

``` r
sol$dual |>
  filter(symbol == "eqDemand") |>
  select(symbol, i1, marginal)
```

``` out
     symbol     i1 marginal
     <char> <char>    <num>
1: eqDemand  north 100.0000
2: eqDemand  south 163.3333
```

[`solve_highs()`](https://optimal2050.github.io/multimod/r/reference/solve_highs.html):
`objective`, `status_message`, `primal` (`value`, `reduced_cost`),
`dual` (`value`, `marginal`), `lp`; every row and column.

``` r
gl$model$variables$vGen$solution
```

``` out
  tech region value
1 coal  south   600
2 wind  north  1000
```

[`solve_gmpl()`](https://optimal2050.github.io/multimod/r/reference/solve_gmpl.html),
[`solve_jump()`](https://optimal2050.github.io/multimod/r/reference/solve_jump.html),
[`solve_pyomo()`](https://optimal2050.github.io/multimod/r/reference/solve_pyomo.html)
fill `$variables[[v]]$solution`, **non-zeros only**; so does
`solve_highs(attach = TRUE)`, the default, with every tuple.

- [`read_mps_solution()`](https://optimal2050.github.io/multimod/r/reference/read_mps_solution.html):
  a solver's file decoded into the shape of
  [`solve_highs()`](https://optimal2050.github.io/multimod/r/reference/solve_highs.html).
- `write_solution(sol, dir)`: a file per variable;
  [`write_energyrt_output()`](https://optimal2050.github.io/multimod/r/reference/write_energyrt_output.html):
  energyRt's layout.
- `compare_solution(path1, path2)`: two solution folders, variable by
  variable.

When routes disagree

``` r
lp <- model_to_lp(toy)
table(lp$row_index$symbol)
```

``` out

eqCapLim   eqCost eqDemand 
       6        1        2 
```

- Rows per equation first, against `constraint_stats.csv` of the JuMP or
  MathProg run. No rows: the domain mapping has no tuples.
- Defaults: matrix and JuMP take `defVal`, MathProg its written
  `default` (`defVal` or 0).
- `Inf` in data: rows dropped from the matrix, 1e20 in MathProg
  (`INF =`).

Build a model in R

|  |  |
|----|----|
| `$sets` | [`new_set()`](https://optimal2050.github.io/multimod/r/reference/new_set.html): members of a dimension |
| `$mappings` | [`new_mapping()`](https://optimal2050.github.io/multimod/r/reference/new_mapping.html): tuples, the *domains* |
| `$parameters` | [`new_parameter()`](https://optimal2050.github.io/multimod/r/reference/new_parameter.html): `dims` + `value`, `defVal` |
| `$variables` | [`new_variable()`](https://optimal2050.github.io/multimod/r/reference/new_variable.html): `domain`, `vtype`, `bounds` |
| `$equations` | [`mm_equation()`](https://optimal2050.github.io/multimod/r/reference/mm_equation.html), [`new_equation()`](https://optimal2050.github.io/multimod/r/reference/new_equation.html) |
| `$objectives` | `list(equation, variable, sense)` |
| `$index_aliases` | [`add_index_aliases()`](https://optimal2050.github.io/multimod/r/reference/add_index_aliases.html) |

``` r
tc <- c("coal", "wind")
mini <- new_model(name = "mini",
  sets = list(
    tech = new_set("tech", data = tc)),
  mappings = list(
    mT = new_mapping("mT", dims = "tech",
      data = data.frame(tech = tc))),
  parameters = list(
    pCost = new_parameter("pCost",
      dims = "tech", data = data.frame(
        tech = tc, value = c(3, 1))),
    pMax = new_parameter("pMax",
      dims = "tech", data = data.frame(
        tech = tc, value = c(20, 6)))),
  variables = list(
    vGen = new_variable("vGen",
      dims = "tech", vtype = "positive"),
    vCost = new_variable("vCost",
      dims = character(0))))
mini$equations$eqMax <- mm_equation(mini,
  "eqMax{tech in mT}:
   vGen[tech] <= pMax[tech]")
mini$equations$eqDem <- mm_equation(mini,
  "eqDem: sum{t in tech} vGen[t] >= 15")
mini$equations$eqCost <- mm_equation(mini,
  "eqCost: vCost =
   sum{t in tech} pCost[t] * vGen[t]")
mini$objectives <- list(list(
  equation = "eqCost", variable = "vCost",
  sense = "minimize"))
mini <- add_index_aliases(mini)
mini_sol <- solve_highs(mini,
  attach = FALSE)
mini_sol$objective
```

``` out
[1] 33
```

- One instance per tuple of the domain mapping; without a `domain`, the
  product of the sets.
- `vtype = "positive"`: `lo = 0`; `bounds = list(lo, up)`; `defVal` for
  absent tuples;
  [`mapping_rule()`](https://optimal2050.github.io/multimod/r/reference/mapping_rule.html):
  a mapping as a join.
- The objective: the equation defining a free scalar variable.

Equations as text

[`mm_equation`](https://optimal2050.github.io/multimod/r/reference/mm_equation.html)`(model, text, desc, lang)`

`lang` `"gmpl"` (default), `"gams"` or `"jump"`: one statement parsed
into the same AST; names resolve against the model.

``` r
cap <- mm_equation(toy,
  "eqCapTotal.. sum((tech, region),
   vCap(tech, region)) =l= 2000;",
  lang = "gams")
as_gmpl(cap, model = toy) |> cat()
```

``` out
s.t. eqCapTotal: sum{t in tech, r in region}(vCap[t,r]) <= 2000;
```

Expressions are trees

``` r
d <- ast_dims("tech", "region")
lim <- ast_expression("*",
  ast_parameter("pAvail", dims = d),
  ast_variable("vCap", dims = d))
as_gams(lim) |> cat()
```

``` out
pAvail[tech,region] * vCap[tech,region]
```

Also
[`ast_constant()`](https://optimal2050.github.io/multimod/r/reference/ast_constant.html),
[`ast_unary()`](https://optimal2050.github.io/multimod/r/reference/ast_unary.html),
[`ast_sum()`](https://optimal2050.github.io/multimod/r/reference/ast_sum.html),
[`ast_prod()`](https://optimal2050.github.io/multimod/r/reference/ast_prod.html);
[`ast_mapping()`](https://optimal2050.github.io/multimod/r/reference/ast_mapping.html)
a domain,
[`ast_when()`](https://optimal2050.github.io/multimod/r/reference/ast_when.html)
a condition,
[`ast_shift()`](https://optimal2050.github.io/multimod/r/reference/ast_shift.html)
a lag.
[`new_equation()`](https://optimal2050.github.io/multimod/r/reference/new_equation.html)
takes them as `lhs`, `rhs`.

Assemble the LP

[`model_to_lp`](https://optimal2050.github.io/multimod/r/reference/model_to_lp.html)`(model, on_duplicate, on_empty_row, …)`

Walks the equations over the data: no generated code needed.
[`solve_highs()`](https://optimal2050.github.io/multimod/r/reference/solve_highs.html)
and
[`write_mps()`](https://optimal2050.github.io/multimod/r/reference/write_mps.html)
call it.

``` r
lp <- model_to_lp(toy)
dim(lp$A)
```

``` out
[1]  9 13
```

A row per domain tuple of an equation, a column per tuple of a variable:
`row_index`, `col_index`. `A` is a sparse `dgCMatrix`; `obj`, `row_lo`,
`row_up`, `col_lo`, `col_up`.

![Non-zeros of the energyRt LP matrix, coloured by order of
magnitude](data:image/png;base64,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)

`model_to_lp(big)`: 19 083 × 19 218, non-zeros by log10 \|a\|

`lp_bounds(lp)` propagates bounds to implied ones. `mm_session(model)`
keeps model, LP and solution between repeated solves: `$build_lp()`,
`$solve()`, `$solution`.

The MPS bundle and GPU

[`write_mps`](https://optimal2050.github.io/multimod/r/reference/write_mps.html)`(model, file, format, stream, presolve, substitute, …)`

The file and, beside it, `<base>_col_index`, `_row_index` (parquet, ipc,
csv): positions to symbols.

``` r
f <- file.path(tempdir(), "toy.mps")
write_mps(toy, f, format = "csv")
run <- solve_mps(f)
mps_sol <- read_mps_solution(
  run$sol_file, index_dir = tempdir(),
  format = "csv")
mps_sol$objective
```

``` out
[1] 198000
```

[`solve_mps`](https://optimal2050.github.io/multimod/r/reference/solve_mps.html)`(file, solver, where, control, …)`

`"highs"` in R, `"julia_highs"` (HiPO), `"cuopt"` on this machine or in
`"wsl"`.

``` r
gpu <- solve_mps(f, solver = "cuopt",
  where = "wsl", control = list(
    method = 1, time_limit = 3600))
```

cuOpt on a local GPU, PDLP;
[`cuopt_watchdog()`](https://optimal2050.github.io/multimod/r/reference/cuopt_watchdog.html)
stops a run that diverges or stalls.
[`read_solver_solution()`](https://optimal2050.github.io/multimod/r/reference/read_solver_solution.html):
a raw solver file.

Large models

- `options(multimod.engine = "native")`: equations with a native plan
  run in the multithreaded C++ executor.
- `write_mps(stream = TRUE)`: blocks spooled to disk, then merged; the
  matrix never sits in R.
- `presolve = TRUE`: doubleton rows and proportional columns go while
  writing.
- `substitute =`: definitions eliminated at build time, rebuilt on
  reading; `objective_chain(model)` lists the candidates.

``` r
f2 <- file.path(tempdir(), "s", "toy.mps")
dir.create(dirname(f2))
op <- options(multimod.engine = "native")
write_mps(toy, f2, format = "csv",
  stream = TRUE, substitute = "eqCost")
options(op)
dirname(f2) |> list.files()
```

``` out
[1] "toy.mps"           "toy_col_index.csv"
[3] "toy_dim_names.csv" "toy_objective.csv"
[5] "toy_row_index.csv" "toy_subst"        
[7] "toy_symbols.csv"  
```

[`read_mps_solution()`](https://optimal2050.github.io/multimod/r/reference/read_mps_solution.html)
rebuilds `vCost` from `toy_subst/`.

[`check_matrix_numbers`](https://optimal2050.github.io/multimod/r/reference/check_matrix_numbers.html)`(lp, small, large, …)`

Before a long solve: magnitudes of coefficients, RHS and bounds;
`offenders_row`, `offenders_col` name the families out of range.

``` r
num <- big |>
  model_to_lp() |>
  check_matrix_numbers(verbose = FALSE)
num$summary |>
  select(section, entries, max_abs) |>
  head(3)
```

``` out
    section entries  max_abs
1   COLUMNS   47476 55555.56
2 OBJECTIVE       1     1.00
3       RHS   33597   300.00
```

Fold and trim

[`create_fold_spec`](https://optimal2050.github.io/multimod/r/reference/create_fold_spec.html)`(model, fold_dims, …)`

Per parameter: is it constant along a dimension within each group of a
validation mapping?

``` r
spec <- create_fold_spec(big,
  list(timeslice = list(
    tech = "mTechTimeslice",
    comm = "mCommTimeslice")),
  verbose = FALSE)
big_f <- fold_model(big, spec,
  verbose = FALSE)
get_fold_summary(big_f, "data.frame") |>
  select(parameter, compression) |>
  head(2)
```

``` out
      parameter compression
1 pTechCinp2use       12.0x
2     pTechAfLo       12.0x
```

[`trim_model()`](https://optimal2050.github.io/multimod/r/reference/trim_model.html)
flags symbols without data or instances, deleting nothing
([`get_trim_summary()`](https://optimal2050.github.io/multimod/r/reference/get_trim_summary.html)).
Same optimum; the matrix and the writers honour both.
[`unfold_model()`](https://optimal2050.github.io/multimod/r/reference/unfold_model.html),
[`untrim_model()`](https://optimal2050.github.io/multimod/r/reference/untrim_model.html)
undo;
[`analyze_parameter_redundancy()`](https://optimal2050.github.io/multimod/r/reference/analyze_parameter_redundancy.html)
measures first.

Workspace, data, JSON

[`save_model`](https://optimal2050.github.io/multimod/r/reference/save_model.html)`(model, path, format, keep_in_memory, …)`

`model.rds` + a file per symbol: parquet (default), ipc, csv.
[`load_model()`](https://optimal2050.github.io/multimod/r/reference/load_model.html)
reads it back.

``` r
ws2 <- tempfile("ws-")
toy_disk <- save_model(toy, ws2,
  format = "csv", verbose = FALSE,
  keep_in_memory = FALSE)
get_data(toy_disk, "pDemand")
```

``` out
  region value
1  north  1000
2  south   600
```

[`get_data()`](https://optimal2050.github.io/multimod/r/reference/get_data.html)
reads from memory or disk;
[`update_parameter()`](https://optimal2050.github.io/multimod/r/reference/update_parameter.html),
[`update_mapping()`](https://optimal2050.github.io/multimod/r/reference/update_mapping.html),
[`add_set_data()`](https://optimal2050.github.io/multimod/r/reference/add_set_data.html)
change data.

``` r
js <- model_to_json(toy)
toy_back <- model_from_json(js)
eq_list <- ast_to_json(eq)
eq_back <- ast_from_json(eq_list)
```

A neutral JSON form of a model (`path =` writes it) or of one node, as a
list;
[`ast_schema()`](https://optimal2050.github.io/multimod/r/reference/ast_schema.html)
describes the nodes,
[`validate_ast()`](https://optimal2050.github.io/multimod/r/reference/validate_ast.html)
checks one.

Paths to the toolchains

`glpsol`, Julia and Python are looked up in the session option
([`set_multimod_glpsol()`](https://optimal2050.github.io/multimod/r/reference/multimod-config.html),
[`set_multimod_julia()`](https://optimal2050.github.io/multimod/r/reference/multimod-config.html),
[`set_multimod_python()`](https://optimal2050.github.io/multimod/r/reference/multimod-config.html)),
the environment (`MULTIMOD_GLPSOL`, ...), `.multimod.yml`, then the
glpsol package, the conda env `multimod`, `PATH`.

[`multimod_config_show()`](https://optimal2050.github.io/multimod/r/reference/multimod-config.html)
prints each path and its source,
[`multimod_config_write()`](https://optimal2050.github.io/multimod/r/reference/multimod-config.html)
writes the YAML.
[`mm_setup_python()`](https://optimal2050.github.io/multimod/r/reference/mm_setup_python.html)
makes a conda env with pyomo, highspy, pyarrow, the only function that
installs;
[`mm_check_python()`](https://optimal2050.github.io/multimod/r/reference/mm_check_python.html)
tests one.

Pitfalls

- Domain iterators not named after their sets, `{(t,r) in mTR}`: the
  matrix route solves,
  [`as_jump()`](https://optimal2050.github.io/multimod/r/reference/as_jump.html)
  stops and `glpsol` rejects the file. Write `{(tech,region) in mTR}`.
- A model built in R has no index aliases:
  [`as_jump()`](https://optimal2050.github.io/multimod/r/reference/as_jump.html)
  and
  [`write_jump()`](https://optimal2050.github.io/multimod/r/reference/write_jump.html)
  stop until
  [`add_index_aliases()`](https://optimal2050.github.io/multimod/r/reference/add_index_aliases.html);
  [`as_jump()`](https://optimal2050.github.io/multimod/r/reference/as_jump.html)
  also needs `model =`.
- A plain set as the domain of an
  [`mm_equation()`](https://optimal2050.github.io/multimod/r/reference/mm_equation.html),
  `{r in region}`, is read as a mapping named `region`:
  [`model_to_lp()`](https://optimal2050.github.io/multimod/r/reference/model_to_lp.html)
  stops. Give a mapping, `{region in mR}`.
- An MPS file names rows and columns by position (`r0`, `c0`): without
  the index tables written beside it the solution cannot be decoded.
- Generated-code solutions hold non-zeros only: a merge with the matrix
  route leaves `NA` where that reports 0.
- [`write_gams()`](https://optimal2050.github.io/multimod/r/reference/write_gams.html)
  output needs edits before GAMS runs it;
  [`export_model_source()`](https://optimal2050.github.io/multimod/r/reference/export_model_source.html)
  ships the original GAMS source of `big`.

See also:
[energyRt](https://energyRt.org/articles/cheatsheet-get-started.html) ·
[nestedscales](https://optimal2050.github.io/nestedscales/r/articles/cheatsheet-nestedscales.html)
·
[timescales](https://optimal2050.github.io/timescales/r/articles/cheatsheet-timescales.html)
