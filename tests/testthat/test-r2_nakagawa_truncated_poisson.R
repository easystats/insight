skip_on_cran()

skip_if_not_installed("glmmTMB")
skip_if_not_installed("MuMIn")
skip_if_not_installed("performance", minimum_version = "0.12.1")


# ==============================================================================
# neg-binomial1 zero-inflated mixed models, glmmTMB
# ==============================================================================

test_that("glmmTMB, truncated_poisson", {
  data(Salamanders, package = "glmmTMB")

  m <- glmmTMB::glmmTMB(
    count ~ spp + mined + (1 | site),
    ziformula = ~ spp + mined,
    family = glmmTMB::truncated_poisson(),
    data = glmmTMB::Salamanders
  )

  # truncated only works for full model
  expect_warning(performance::r2_nakagawa(m, model_component = "conditional"), regexp = "hurdle families")

  # full model
  out <- performance::r2_nakagawa(m)
  expect_equal(out$R2_conditional, 0.2839070, tolerance = 1e-4, ignore_attr = TRUE)
  expect_equal(out$R2_marginal, 0.2511671, tolerance = 1e-4, ignore_attr = TRUE)

  # MuMIn:::r.squaredGLMM.glmmTMB() warns that the effects of the zero-inflation
  # model are ignored and passes the model to the merMod method. For families
  # that it does not know (such as truncated_poisson), this method calls
  # insight::get_variance_residual() for the distribution variance, and uses the
  # fixed effects of the conditional model. The values are thus the ones of the
  # conditional model with insight's variance of the full response. This
  # confirms the fixed effects and random effects variances, but is no
  # independent check of the distribution variance, which is validated in
  # "test-get_variance_glmmTMB_families.R".
  out1 <- suppressWarnings(MuMIn::r.squaredGLMM(m))
  expect_equal(out1[1, "R2m"], out$R2_marginal, ignore_attr = TRUE, tolerance = 1e-4)
  expect_equal(out1[1, "R2c"], out$R2_conditional, ignore_attr = TRUE, tolerance = 1e-4)
})
