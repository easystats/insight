test_that("get_predicted_ci() uses vcov-based standard errors on the link scale, #797", {
  skip_if_not_installed("lme4")
  data(cbpp, package = "lme4")
  m <- lme4::glmer(
    cbind(incidence, size - incidence) ~ period + (1 | herd),
    data = cbpp,
    family = binomial
  )
  mm <- get_modelmatrix(m)
  expected <- sqrt(diag(mm %*% as.matrix(stats::vcov(m)) %*% t(mm)))
  out <- get_predicted_ci(m, stats::predict(m, type = "link"), data = cbpp)
  expect_equal(out$SE, unname(expected), tolerance = 1e-4, ignore_attr = TRUE)
  # link-scale predictions give intervals that contain the predictions
  expect_true(all(out$CI_low < stats::predict(m, type = "link")))
  expect_true(all(out$CI_high > stats::predict(m, type = "link")))
})

test_that("get_predicted_ci() differs from get_predicted() for glmmTMB, #797", {
  skip_if_not_installed("glmmTMB")
  m <- glmmTMB::glmmTMB(Petal.Width ~ Sepal.Length + (1 | Species), iris, REML = TRUE)
  mm <- get_modelmatrix(m)
  expected <- sqrt(diag(mm %*% as.matrix(stats::vcov(m)$cond) %*% t(mm)))
  out <- get_predicted_ci(m, stats::predict(m))
  expect_equal(out$SE, unname(expected), tolerance = 1e-4, ignore_attr = TRUE)
})
