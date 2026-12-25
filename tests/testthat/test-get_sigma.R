test_that("get_sigma, confidence intervals", {
  m <- stats::lm(mpg ~ hp + gear, data = mtcars)
  out <- get_sigma(m, ci = 0.95)
  # Kutner et al., Applied Linear Statistical Models: SSE / sigma^2 has a
  # chi-squared distribution with n - p degrees of freedom
  expect_equal(
    unlist(attributes(out)[c("CI_low", "CI_high")]),
    sqrt(stats::deviance(m) / stats::qchisq(c(0.975, 0.025), 29)),
    tolerance = 1e-6,
    ignore_attr = TRUE
  )
  expect_null(attributes(get_sigma(m))$CI_low)
})

test_that("get_sigma, no confidence intervals if sigma is not based on the deviance", {
  skip_if_not_installed("lme4")
  data(sleepstudy, package = "lme4")
  m <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = sleepstudy)
  expect_equal(
    as.numeric(get_sigma(m, ci = 0.95)),
    stats::sigma(m),
    tolerance = 1e-6
  )
  expect_null(attributes(get_sigma(m, ci = 0.95))$CI_low)
})
