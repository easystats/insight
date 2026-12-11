skip_on_cran()
skip_if_not_installed("unmarked")

set.seed(123)
site_covs <- data.frame(elev = rnorm(100), forest = rnorm(100))
obs_covs <- list(wind = matrix(rnorm(300), 100, 3))
umf <- unmarked::unmarkedFrameOccu(
  y = matrix(rbinom(300, 1, 0.5), 100, 3),
  siteCovs = site_covs,
  obsCovs = obs_covs
)
m1 <- unmarked::occu(~wind ~ elev + forest, data = umf)
umf_c <- unmarked::unmarkedFramePCount(
  y = matrix(rpois(300, 2), 100, 3),
  siteCovs = site_covs[, "elev", drop = FALSE],
  obsCovs = obs_covs
)
m2 <- unmarked::pcount(~wind ~ elev, data = umf_c, K = 15, mixture = "P")

test_that("model_info", {
  expect_true(is_model(m1))
  expect_true(is_model_supported(m1))
  expect_true(model_info(m1)$is_binomial)
  expect_true(model_info(m1)$is_logit)
  expect_true(model_info(m2)$is_poisson)
  expect_true(model_info(m2)$is_count)
})

test_that("find_formula, find_predictors", {
  f <- find_formula(m1)
  expect_identical(f$conditional, ~ elev + forest, ignore_attr = TRUE)
  expect_identical(f$detection, ~wind, ignore_attr = TRUE)
  expect_identical(find_predictors(m1, flatten = TRUE), c("elev", "forest"))
  expect_identical(find_predictors(m2, flatten = TRUE), "elev")
})

test_that("find_parameters, get_parameters, get_varcov", {
  expect_identical(
    find_parameters(m1),
    list(
      conditional = c("(Intercept)", "elev", "forest"),
      detection = c("(Intercept)", "wind")
    )
  )
  p <- get_parameters(m1)
  expect_identical(nrow(p), 5L)
  expect_equal(p$Estimate, unname(unmarked::coef(m1)), tolerance = 1e-6)
  expect_identical(nrow(get_parameters(m1, component = "detection")), 2L)
  expect_identical(dim(get_varcov(m1)), c(5L, 5L))
  expect_identical(dim(get_varcov(m1, component = "conditional")), c(3L, 3L))
})

test_that("get_data, n_obs, links", {
  d <- get_data(m1)
  expect_identical(nrow(d), 300L)
  expect_true(all(c("y", "elev", "forest", "wind") %in% colnames(d)))
  expect_identical(n_obs(m1), 100L)
  expect_equal(link_inverse(m1)(0), 0.5, ignore_attr = TRUE)
  expect_equal(link_inverse(m2)(0), 1, ignore_attr = TRUE)
  expect_equal(link_function(m1)(0.5), 0, ignore_attr = TRUE)
})
