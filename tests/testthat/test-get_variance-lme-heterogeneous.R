skip_if_not_installed("nlme")
skip_if_not_installed("reformulas")

.lme_conditional_variances <- function(model) {
  individuals <- unique(as.character(nlme::getGroups(model)))
  unlist(lapply(individuals, function(id) {
    covariance <- nlme::getVarCov(model, individuals = id, type = "conditional")
    diag(covariance[[1]])
  }), use.names = FALSE)
}

test_that("lme residual variance averages the conditional variances with varIdent and AR1", {
  data <- nlme::Orthodont
  fit <- nlme::lme(
    distance ~ age + Sex,
    random = ~ 1 | Subject,
    weights = nlme::varIdent(form = ~ 1 | Sex),
    correlation = nlme::corAR1(value = 0.4, form = ~ I(age / 2) | Subject, fixed = TRUE),
    data = data
  )

  covariance <- nlme::getVarCov(fit, individuals = as.character(data$Subject[1]), type = "conditional")
  expect_gt(abs(covariance[[1]][1, 2]), 0)
  expected <- mean(.lme_conditional_variances(fit))
  variance <- get_variance(fit)
  expect_equal(variance$var.distribution, expected, tolerance = 1e-6)
  expect_equal(variance$var.residual, expected, tolerance = 1e-6)
  expect_equal(get_variance_distribution(fit), c(var.distribution = expected), tolerance = 1e-6)
  expect_equal(get_variance_residual(fit), c(var.residual = expected), tolerance = 1e-6)
})

test_that("lme residual variance is invariant to the scale of fixed variance weights", {
  data <- nlme::Orthodont
  data$distance[c(1, 52, 90)] <- NA
  original <- nlme::lme(
    distance ~ age + Sex,
    random = ~ 1 | Subject,
    weights = nlme::varFixed(~age),
    data = data,
    na.action = stats::na.exclude
  )
  rescaled <- nlme::lme(
    distance ~ age + Sex,
    random = ~ 1 | Subject,
    weights = nlme::varFixed(~ I(10 * age)),
    data = data,
    na.action = stats::na.exclude
  )

  conditional <- .lme_conditional_variances(original)
  expect_length(conditional, stats::nobs(original))
  expect_equal(get_variance_residual(original), c(var.residual = mean(conditional)), tolerance = 1e-6)
  expect_equal(get_variance_residual(rescaled), c(var.residual = mean(conditional)), tolerance = 1e-6)
  expect_equal(get_variance_residual(original), get_variance_residual(rescaled), tolerance = 1e-6)
})
