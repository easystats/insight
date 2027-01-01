skip_on_cran()
skip_on_os("mac")
skip_if_not_installed("lme4")
skip_if_not_installed("performance")

set.seed(123)
# models without predictors are their own null model
d_bayes <- data.frame(g = factor(rep(1:20, each = 15)), n = 10L)
eta <- 0.5 + rep(rnorm(20, sd = 0.6), each = 15)
d_bayes$count <- stats::rnbinom(300, mu = exp(eta), size = 1.5)
d_bayes$time <- stats::rgamma(300, shape = 3, rate = 3 / exp(eta))
p <- stats::plogis(eta)
d_bayes$success <- stats::rbinom(300, 10, stats::rbeta(300, 8 * p, 8 * (1 - p)))

test_that("get_variance, dispersion of negative binomial models from rstanarm", {
  skip_if_not_installed("rstanarm")
  m <- skip_if_fit_failed(rstanarm::stan_glmer(
    count ~ 1 + (1 | g),
    data = d_bayes,
    family = rstanarm::neg_binomial_2(),
    chains = 1,
    iter = 500,
    seed = 123,
    refresh = 0
  ))
  expect_silent({
    out <- get_variance(m, null_model = m)
  })
  size <- mean(as.matrix(m)[, "reciprocal_dispersion"])
  mu <- exp(lme4::fixef(m)[[1]] + 0.5 * out$var.random)
  expect_equal(out$var.residual, log1p(1 / mu + 1 / size), tolerance = 1e-6)
  out <- get_variance(m, null_model = m, approximation = "delta")
  expect_equal(out$var.residual, 1 / mu + 1 / size, tolerance = 1e-6)
})

test_that("get_variance, dispersion of Gamma models from rstanarm", {
  skip_if_not_installed("rstanarm")
  m <- skip_if_fit_failed(rstanarm::stan_glmer(
    time ~ 1 + (1 | g),
    data = d_bayes,
    family = Gamma("log"),
    chains = 1,
    iter = 500,
    seed = 123,
    refresh = 0
  ))
  out <- get_variance(m, null_model = m)
  shape <- mean(as.matrix(m)[, "shape"])
  expect_equal(out$var.residual, log1p(1 / shape), tolerance = 1e-6)
  # the coefficient of variation is `sigma()` of the lme4 model
  m <- suppressWarnings(lme4::glmer(time ~ 1 + (1 | g), d_bayes, family = Gamma("log")))
  expect_equal(out$var.residual, log1p(stats::sigma(m)^2), tolerance = 0.1)
})

test_that("get_variance, dispersion of negative binomial models from brms", {
  skip_if_not_installed("brms")
  skip_if_not_installed("BH")
  skip_if_not_installed("RcppEigen")
  m <- suppressMessages(skip_if_fit_failed(brms::brm(
    count ~ 1 + (1 | g),
    data = d_bayes,
    family = brms::negbinomial(),
    chains = 1,
    iter = 500,
    seed = 123,
    refresh = 0
  )))
  out <- get_variance(m, null_model = m)
  shape <- mean(as.data.frame(m)$shape)
  mu <- exp(brms::fixef(m)[1, 1] + 0.5 * out$var.random)
  expect_equal(out$var.residual, log1p(1 / mu + 1 / shape), tolerance = 1e-6)
})

test_that("get_variance, beta-binomial models from brms", {
  skip_if_not_installed("brms", minimum_version = "2.17.0")
  skip_if_not_installed("BH")
  skip_if_not_installed("RcppEigen")
  m <- suppressMessages(skip_if_fit_failed(brms::brm(
    success | trials(n) ~ 1 + (1 | g),
    data = d_bayes,
    family = brms::beta_binomial(),
    chains = 1,
    iter = 500,
    seed = 123,
    refresh = 0
  )))
  expect_true(model_info(m)$is_betabinomial)
  expect_true(model_info(m)$is_binomial)
  # the variance of the binomial part depends on the number of trials
  expect_equal(.binomial_response_weight(m), 10, tolerance = 1e-6)

  out <- get_variance(m, null_model = m)
  phi <- mean(as.data.frame(m)$phi)
  b0 <- brms::fixef(m)[1, 1]
  tau2 <- out$var.random
  mu <- stats::plogis(b0 - 0.5 * tau2 * tanh(b0 * (1 + 2 * exp(-0.5 * tau2)) / 6))
  expect_equal(
    out$var.residual,
    pi^2 / 30 + trigamma(mu * phi) + trigamma((1 - mu) * phi),
    tolerance = 1e-6
  )
})

test_that("get_variance, dispersion parameter of Bayesian models", {
  # only the draws of the parameter are needed, so we do not fit models
  model <- function(class) structure(list(), class = c("mock_draws", class))
  draws <- function(x, variable = NULL, pars = NULL, ...) {
    c(shape = 4, phi = 8, reciprocal_dispersion = 2)[c(variable, pars)]
  }
  registerS3method("as.matrix", "mock_draws", draws, envir = asNamespace("base"))
  expect_identical(.dispersion_bayesian(model("brmsfit"), "negbinomial"), 4)
  expect_identical(.dispersion_bayesian(model("brmsfit"), "gamma"), 0.5)
  expect_identical(.dispersion_bayesian(model("brmsfit"), "beta"), 8)
  expect_identical(.dispersion_bayesian(model("brmsfit"), "beta_binomial"), 8)
  expect_identical(.dispersion_bayesian(model("stanreg"), "negative binomial"), 2)
  expect_identical(.dispersion_bayesian(model("stanreg"), "Gamma"), 0.5)
  # no dispersion parameter, or not a Bayesian model
  expect_null(.dispersion_bayesian(model("brmsfit"), "poisson"))
  expect_null(.dispersion_bayesian(model("stanreg"), "gaussian"))
  expect_null(.dispersion_bayesian(model("glmmTMB"), "beta"))
})
