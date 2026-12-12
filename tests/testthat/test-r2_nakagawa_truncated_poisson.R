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
  expect_warning(performance::r2_nakagawa(m, model_component = "conditional"))

  # full model
  out <- performance::r2_nakagawa(m)
  expect_equal(out$R2_conditional, 0.2839070, tolerance = 1e-4, ignore_attr = TRUE)
  expect_equal(out$R2_marginal, 0.2511671, tolerance = 1e-4, ignore_attr = TRUE)

  # MuMIn ignores the zero part of hurdle models, so the values of the full
  # model are not comparable. The value of the full model is validated in
  # "test-get_variance_glmmTMB_families.R".
})
