skip_on_cran()
skip_on_os("mac")
skip_if_not_installed("brms")
skip_if_not_installed("performance")

set.seed(123)
d_offset <- data.frame(
  g = factor(rep(1:20, each = 15)),
  x = rnorm(300),
  time = runif(300, 0.5, 4)
)
d_offset$y <- stats::rpois(
  300,
  d_offset$time * exp(0.5 + 0.3 * d_offset$x + rep(rnorm(20, sd = 0.6), each = 15))
)

test_that("get_modelmatrix, brms model with an offset as only term", {
  m <- brms::brm(
    y ~ offset(log(time)) + (1 | g),
    data = d_offset,
    family = poisson(),
    empty = TRUE
  )
  out <- get_modelmatrix(m)
  expect_identical(dim(out), c(300L, 1L))
  expect_identical(colnames(out), "(Intercept)")
  expect_true(all(out == 1))
})

test_that("get_variance, brms model with offset and uncorrelated random slopes", {
  skip_if_not_installed("BH")
  skip_if_not_installed("RcppEigen")
  m <- suppressMessages(skip_if_fit_failed(brms::brm(
    y ~ x + offset(log(time)) + (1 + x || g),
    data = d_offset,
    family = poisson(),
    chains = 1,
    iter = 500,
    seed = 123,
    refresh = 0
  )))

  # covariance matrix without correlation
  sds <- brms::VarCorr(m)$g$sd[, 1]
  vc <- get_mixed_info(m)$vc$g
  expect_equal(vc, diag(sds^2), tolerance = 1e-6, ignore_attr = TRUE)
  expect_identical(dimnames(vc), rep(list(c("(Intercept)", "x")), 2))

  expect_silent({
    out <- get_variance(m, null_model = m)
  })
  b <- brms::fixef(m)[, 1]
  expect_equal(out$var.random, sum(sds^2 * c(1, mean(d_offset$x^2))), tolerance = 1e-6)
  # the offset is not part of the fixed effects variance
  expect_equal(out$var.fixed, b[[2]]^2 * var(d_offset$x), tolerance = 1e-6)
  # the mean of the response depends on the offset
  mu <- mean(exp(b[[1]] + log(d_offset$time) + 0.5 * out$var.random))
  expect_equal(out$var.residual, log1p(1 / mu), tolerance = 1e-6)
})
