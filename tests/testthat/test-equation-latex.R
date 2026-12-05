# `equation_latex()`: the parts of a typeset equation, on the bundled energy
# model (its equations carry conditions; the toy model's do not).

energy_model <- function() example_models$energyRt$multimod

test_that("equation_latex() returns the parts, conditions as placeholders", {
  m <- energy_model()
  p <- equation_latex(m$equations$eqTechCap, model = m)
  expect_named(p, c("name", "desc", "index", "domain", "relation", "body", "where"))
  expect_equal(p$name, "eqTechCap")
  expect_equal(p$desc, "Technology capacity")
  expect_equal(p$relation, "=")
  expect_match(p$index, "\\texttt{h},\\texttt{r},\\texttt{y}", fixed = TRUE)
  expect_match(p$domain, "mTechSpan", fixed = TRUE)
  expect_length(p$body, 1L)
  expect_match(p$body, "\\psi_{1}", fixed = TRUE)
  expect_equal(names(p$where), c("\\psi_{1}", "\\psi_{2}"))
  expect_match(p$where[[1]], "mTechNew", fixed = TRUE)
  expect_false(grepl("mTechNew", p$body, fixed = TRUE))
})

test_that("maps = 'drop' removes the conditions, 'inline' keeps them in place", {
  m <- energy_model()
  eq <- m$equations$eqTechCap
  dropped <- equation_latex(eq, model = m, maps = "drop")
  expect_length(dropped$where, 0L)
  expect_false(grepl("psi|mTechNew|ordYear", dropped$body))
  expect_match(dropped$body, "vTechNewCap", fixed = TRUE)
  expect_match(dropped$domain, "mTechSpan", fixed = TRUE)
  inline <- equation_latex(eq, model = m, maps = "inline")
  expect_length(inline$where, 0L)
  expect_match(inline$body, "mTechNew", fixed = TRUE)
  expect_false(grepl("psi", inline$body, fixed = TRUE))
})

test_that("a scalar equation has no index and no domain", {
  m <- energy_model()
  p <- equation_latex(m$equations$eqObjective, model = m, maps = "drop")
  expect_equal(p$index, "")
  expect_null(p$domain)
  expect_match(p$body, "vTotalCost", fixed = TRUE)
})

test_that("every equation of both bundled models renders without conditions", {
  for (m in list(example_models$toy, energy_model())) {
    for (eq in m$equations) {
      p <- equation_latex(eq, model = m, maps = "drop")
      expect_true(nzchar(p$body))
      expect_false(grepl("psi", p$body, fixed = TRUE))
    }
  }
})

test_that("as_latex() on an equation is assembled from the same parts", {
  m <- energy_model()
  eq <- remap_ast_elements(m$equations$eqTechAfUp, list(when = "condition"))
  p <- equation_latex(m$equations$eqTechAfUp, model = m)
  tex <- as_latex(eq, model = m)
  expect_match(tex, p$body, fixed = TRUE)
  expect_match(tex, paste0(names(p$where)[1], " := ", p$where[[1]]), fixed = TRUE)
  expect_match(tex, "\\begin{aligned}", fixed = TRUE)
  expect_error(equation_latex("eqTechCap"), "mm_equation")
})
