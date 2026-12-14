skip_on_cran()

skip_if_not_installed("glmmTMB")
skip_if_not_installed("performance", minimum_version = "0.12.1")


# ==============================================================================
# beta mixed models, glmmTMB
# ==============================================================================

skip_if_not_installed("betareg")

test_that("glmmTMB, beta_family", {
  # dataset ---------------------------------
  data(FoodExpenditure, package = "betareg")
  m <- glmmTMB::glmmTMB(
    I(food / income) ~ income + (1 | persons),
    data = FoodExpenditure,
    family = glmmTMB::beta_family()
  )
  out <- suppressWarnings(performance::r2_nakagawa(m, verbose = FALSE))
  # MuMIn::r.squaredGLMM() calls insight::get_variance_residual() for glmmTMB
  # models, so it cannot serve as an independent reference. Values changed in
  # #381: the distribution-specific variance used the log-link approximation
  # (0.0606), now the delta method on the logit scale is used. Before, R2
  # was 0.358 (marginal) and 0.676 (conditional).
  expect_equal(out$R2_marginal, 0.2669523, ignore_attr = TRUE, tolerance = 1e-4)
  expect_equal(out$R2_conditional, 0.5039378, ignore_attr = TRUE, tolerance = 1e-4)

  # independent reference: delta method and exact variance of logit(y),
  # evaluated at the mean of the null model
  b0 <- unname(glmmTMB::fixef(null_model(m))$cond)
  mu <- stats::plogis(b0)
  phi <- stats::sigma(m)
  expect_equal(
    get_variance_distribution(m, verbose = FALSE),
    1 / (mu * (1 - mu) * (1 + phi)),
    tolerance = 1e-4,
    ignore_attr = TRUE
  )
  expect_equal(
    get_variance_distribution(m, approximation = "trigamma", verbose = FALSE),
    trigamma(mu * phi) + trigamma((1 - mu) * phi),
    tolerance = 1e-4,
    ignore_attr = TRUE
  )
})
