skip_on_cran()

test_that("binomial prediction intervals use the number of trials", {
  set.seed(1)
  n_trials <- rep(c(5, 10, 20, 40), each = 5)
  x <- seq(-1, 1, length.out = 20)
  successes <- stats::rbinom(20, n_trials, stats::plogis(0.5 * x))
  d <- data.frame(x = x, s = successes, f = n_trials - successes, n = n_trials)
  m <- glm(cbind(s, f) ~ x, data = d, family = binomial())

  out <- as.data.frame(get_predicted(m, predict = "prediction", ci = 0.9))
  p <- stats::fitted(m)
  expect_equal(out$CI_low, stats::qbinom(0.05, n_trials, p) / n_trials, tolerance = 1e-6)
  expect_equal(out$CI_high, stats::qbinom(0.95, n_trials, p) / n_trials, tolerance = 1e-6)
  # intervals shrink with the number of trials
  width <- out$CI_high - out$CI_low
  expect_lt(mean(width[n_trials == 40]), mean(width[n_trials == 5]))

  # proportion response with weights gives the same intervals
  d$prop <- d$s / d$n
  m2 <- glm(prop ~ x, data = d, weights = n, family = binomial())
  out2 <- as.data.frame(get_predicted(m2, predict = "prediction", ci = 0.9))
  expect_equal(out2$CI_low, out$CI_low, tolerance = 1e-6)
  expect_equal(out2$CI_high, out$CI_high, tolerance = 1e-6)

  # new data without the response: one trial, with a warning
  expect_warning(
    get_predicted(m, data = data.frame(x = c(-1, 0)), predict = "prediction", ci = 0.9),
    regex = "number of trials"
  )
})

test_that("binary binomial prediction intervals are unchanged", {
  m <- glm(am ~ wt, data = mtcars, family = binomial())
  out <- as.data.frame(get_predicted(m, predict = "prediction", ci = 0.95))
  p <- stats::fitted(m)
  expect_equal(out$CI_low, stats::qbinom(0.025, 1, p), tolerance = 1e-6, ignore_attr = TRUE)
  expect_equal(out$CI_high, stats::qbinom(0.975, 1, p), tolerance = 1e-6, ignore_attr = TRUE)
  expect_silent(get_predicted(m, predict = "prediction", ci = 0.95))
})

test_that("Gamma prediction intervals are quantiles of the Gamma distribution", {
  set.seed(2)
  d <- data.frame(x = stats::runif(200))
  mu <- exp(1 + 0.5 * d$x)
  d$y <- stats::rgamma(200, shape = 4, scale = mu / 4)
  m <- glm(y ~ x, data = d, family = Gamma(link = "log"))
  phi <- summary(m)$dispersion
  expect_equal(get_dispersion(m), phi, tolerance = 1e-8)
  out <- as.data.frame(get_predicted(m, predict = "prediction", ci = 0.9))
  fit <- stats::fitted(m)
  q_low <- stats::qgamma(0.05, shape = 1 / phi, scale = fit * phi)
  q_high <- stats::qgamma(0.95, shape = 1 / phi, scale = fit * phi)
  expect_equal(out$CI_low, q_low, tolerance = 1e-6, ignore_attr = TRUE)
  expect_equal(out$CI_high, q_high, tolerance = 1e-6, ignore_attr = TRUE)
  expect_true(all(out$CI_low < out$Predicted & out$Predicted < out$CI_high))
  # coverage of the true distribution, with a large sample
  new <- data.frame(x = rep(0.5, 1))
  pi_new <- as.data.frame(get_predicted(m, data = new, predict = "prediction", ci = 0.9))
  draws <- stats::rgamma(1e5, shape = 4, scale = exp(1 + 0.25) / 4)
  expect_equal(mean(draws >= pi_new$CI_low & draws <= pi_new$CI_high), 0.9, tolerance = 0.03)

  # default inverse link
  m_inv <- glm(y ~ x, data = d, family = Gamma())
  out <- as.data.frame(get_predicted(m_inv, predict = "prediction", ci = 0.9))
  expect_true(all(out$CI_low < out$Predicted & out$Predicted < out$CI_high))
})

test_that("Gamma glmer prediction intervals work", {
  skip_if_not_installed("lme4")
  set.seed(3)
  d <- data.frame(x = stats::runif(120), g = factor(rep(1:12, 10)))
  d$y <- stats::rgamma(120, shape = 5, scale = exp(1 + 0.3 * d$x) / 5)
  m <- suppressMessages(lme4::glmer(y ~ x + (1 | g), data = d, family = Gamma(link = "log")))
  out <- as.data.frame(get_predicted(m, predict = "prediction", ci = 0.9))
  phi <- get_dispersion(m)
  fit <- stats::fitted(m)
  q_low <- stats::qgamma(0.05, shape = 1 / phi, scale = fit * phi)
  expect_equal(out$CI_low, q_low, tolerance = 1e-4, ignore_attr = TRUE)
})

test_that("unsupported families give confidence intervals with a warning", {
  m <- glm(mpg ~ wt, data = mtcars, family = inverse.gaussian(link = "log"))
  expect_warning(
    get_predicted(m, predict = "prediction", ci = 0.95),
    regex = "not available"
  )
  out <- suppressWarnings(get_predicted(m, predict = "prediction", ci = 0.95))
  expect_equal(
    as.data.frame(out)$CI_low,
    suppressWarnings(as.data.frame(get_predicted(m, predict = "expectation", ci = 0.95))$CI_low),
    tolerance = 1e-6
  )
})
