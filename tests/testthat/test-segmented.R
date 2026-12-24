skip_on_cran()
skip_if_not_installed("segmented")

set.seed(12)
d <- data.frame(x = 1:100, z = runif(100))
d$y <- 2 + 1.5 * pmax(d$x - 35, 0) - 1.5 * pmax(d$x - 70, 0) + rnorm(100, 0, 2)
d$cnt <- rpois(100, exp(1 + 1.8 * pmax(d$z - 0.6, 0)))
m_lm <- suppressWarnings(segmented::segmented(
  lm(y ~ x, data = d),
  seg.Z = ~x,
  psi = c(30, 60)
))
m_glm <- suppressWarnings(segmented::segmented(
  glm(cnt ~ z, data = d, family = poisson()),
  seg.Z = ~z,
  psi = 0.5
))

test_that("find_formula, find_predictors, find_response", {
  expect_identical(format(find_formula(m_lm)$conditional), "y ~ x")
  expect_identical(find_predictors(m_lm, flatten = TRUE), "x")
  expect_identical(find_predictors(m_glm, flatten = TRUE), "z")
  expect_identical(find_response(m_lm), "y")
})

test_that("get_data", {
  expect_named(get_data(m_lm, verbose = FALSE), c("x", "y"))
  expect_named(get_data(m_lm, source = "mf", verbose = FALSE), c("y", "x"))
  expect_identical(nrow(get_data(m_glm, verbose = FALSE)), 100L)
})

test_that("find_statistic", {
  expect_identical(find_statistic(m_lm), "t-statistic")
  expect_identical(find_statistic(m_glm), "z-statistic")
})

test_that("model_info", {
  expect_true(model_info(m_lm)$is_linear)
  expect_true(model_info(m_glm)$is_poisson)
})

test_that("get_data restores variables in scale()", {
  set.seed(1)
  d_scaled <- data.frame(x = 1:100, z = rgamma(100, 6, 1.2))
  d_scaled$y <- pmax(d_scaled$x - 50, 0) + rnorm(100)
  m <- segmented::segmented(lm(y ~ x + scale(z), data = d_scaled), seg.Z = ~x, psi = 50)
  # segmented() drops predictors from the model frame if another package, e.g.
  # logistf, has loaded "formula.tools", which changes as.character() for formulas
  skip_if_not("scale(z)" %in% colnames(m$model))
  expect_equal(get_data(m, source = "frame")$z, d_scaled$z, ignore_attr = TRUE)
})
