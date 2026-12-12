skip_on_cran()
skip_if_not_installed("earth")

m_lm <- earth::earth(mpg ~ wt + hp, data = mtcars)
m_glm <- suppressWarnings(
  earth::earth(am ~ wt + hp, data = mtcars, glm = list(family = binomial))
)

test_that("model_info", {
  expect_true(model_info(m_lm)$is_linear)
  expect_identical(model_info(m_lm)$family, "gaussian")
  expect_true(model_info(m_glm)$is_binomial)
  expect_true(model_info(m_glm)$is_logit)
  expect_true(is_model_supported(m_lm))
})

test_that("n_obs, links", {
  expect_equal(n_obs(m_lm), 32)
  expect_equal(n_obs(m_glm), 32)
  expect_equal(link_inverse(m_lm)(1), 1, ignore_attr = TRUE)
  expect_equal(link_inverse(m_glm)(0), 0.5, ignore_attr = TRUE)
})

test_that("formula, predictors, parameters", {
  expect_identical(find_response(m_lm), "mpg")
  expect_identical(find_predictors(m_lm, flatten = TRUE), c("wt", "hp"))
  expect_identical(nrow(get_data(m_lm, verbose = FALSE)), 32L)
  expect_identical(get_parameters(m_lm)$Parameter, find_parameters(m_lm, flatten = TRUE))
})
