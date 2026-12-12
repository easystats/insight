skip_on_cran()
skip_if_not_installed("mgcv")

set.seed(123)
d <- mtcars
d$cyl <- factor(d$cyl)
d$cnt <- stats::rpois(nrow(d), 3)
d$g <- factor(rep(1:8, 4))
nd <- data.frame(wt = c(2, 3, 4), cyl = factor(c(4, 6, 8)), hp = c(90, 120, 200))

test_that("GAM prediction intervals equal predict.lm() for parametric terms", {
  m_gam <- mgcv::gam(mpg ~ wt + cyl, data = d)
  m_lm <- lm(mpg ~ wt + cyl, data = d)

  expect_silent(
    get_predicted(m_gam, data = nd, predict = "prediction", ci = 0.95)
  )
  out <- as.data.frame(get_predicted(m_gam, data = nd, predict = "prediction", ci = 0.95))
  ref <- stats::predict(m_lm, nd, interval = "prediction", level = 0.95)
  expect_equal(out$Predicted, unname(ref[, "fit"]), tolerance = 1e-6)
  expect_equal(out$CI_low, unname(ref[, "lwr"]), tolerance = 1e-6)
  expect_equal(out$CI_high, unname(ref[, "upr"]), tolerance = 1e-6)

  # same as insight's interval for the lm
  out_lm <- as.data.frame(get_predicted(m_lm, data = nd, predict = "prediction", ci = 0.95))
  expect_equal(out$CI_low, out_lm$CI_low, tolerance = 1e-6)

  # data of the model, and several levels
  out <- as.data.frame(get_predicted(m_gam, predict = "prediction", ci = c(0.8, 0.95)))
  ref <- stats::predict(m_lm, interval = "prediction", level = 0.8)
  expect_equal(out$CI_low_0.8, unname(ref[, "lwr"]), tolerance = 1e-6)
})

test_that("GAM prediction intervals are wider than confidence intervals with smooth terms", {
  m <- mgcv::gam(mpg ~ wt + s(hp), data = d)
  pi_gam <- as.data.frame(get_predicted(m, data = nd, predict = "prediction", ci = 0.95))
  ci_gam <- as.data.frame(get_predicted(m, data = nd, predict = "expectation", ci = 0.95))
  expect_equal(pi_gam$Predicted, ci_gam$Predicted, tolerance = 1e-6)
  expect_true(all(pi_gam$CI_high - pi_gam$CI_low > ci_gam$CI_high - ci_gam$CI_low))
  # variance of the prediction plus the residual variance
  expect_equal(pi_gam$SE^2, ci_gam$SE^2 + m$sig2, tolerance = 1e-6)
})

test_that("GAM confidence intervals and data grids work", {
  m <- mgcv::gam(mpg ~ wt + s(hp), data = d)
  grid <- get_datagrid(m, by = "wt", length = 3)
  out <- as.data.frame(get_predicted(m, data = grid, ci = 0.95))
  ref <- stats::predict(m, grid, se.fit = TRUE)
  expect_equal(out$Predicted, as.numeric(ref$fit), tolerance = 1e-6)
  expect_equal(out$SE, as.numeric(ref$se.fit), tolerance = 1e-6)
  expect_true(all(out$CI_low < out$Predicted & out$Predicted < out$CI_high))
})

test_that("GAM prediction intervals for binomial and Poisson match glm", {
  m_gam <- mgcv::gam(am ~ wt, family = binomial(), data = d)
  m_glm <- glm(am ~ wt, family = binomial(), data = d)
  expect_equal(
    as.data.frame(get_predicted(m_gam, predict = "prediction", ci = 0.95)),
    as.data.frame(get_predicted(m_glm, predict = "prediction", ci = 0.95)),
    tolerance = 1e-4
  )
  m_gam <- mgcv::gam(cnt ~ wt, family = poisson(), data = d)
  m_glm <- glm(cnt ~ wt, family = poisson(), data = d)
  expect_equal(
    as.data.frame(get_predicted(m_gam, predict = "prediction", ci = 0.95)),
    as.data.frame(get_predicted(m_glm, predict = "prediction", ci = 0.95)),
    tolerance = 1e-4
  )
})

test_that("GAM prediction intervals warn for unsupported families", {
  m <- mgcv::gam(mpg ~ s(wt), family = Gamma(link = "log"), data = d)
  expect_warning(
    get_predicted(m, predict = "prediction", ci = 0.95),
    regex = "not available"
  )
  out <- suppressWarnings(get_predicted(m, predict = "prediction", ci = 0.95))
  expect_equal(
    as.data.frame(out),
    as.data.frame(get_predicted(m, predict = "expectation", ci = 0.95)),
    tolerance = 1e-6
  )
})

test_that("glmmTMB prediction intervals for gaussian models match lmer", {
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("lme4")
  m_tmb <- glmmTMB::glmmTMB(mpg ~ wt + (1 | g), data = d, REML = FALSE)
  m_lme4 <- lme4::lmer(mpg ~ wt + (1 | g), data = d, REML = FALSE)
  for (re in c(TRUE, FALSE)) {
    p_tmb <- as.data.frame(
      get_predicted(m_tmb, predict = "prediction", ci = 0.95, include_random = re)
    )
    p_lme4 <- as.data.frame(
      get_predicted(m_lme4, predict = "prediction", ci = 0.95, include_random = re)
    )
    expect_equal(p_tmb$Predicted, p_lme4$Predicted, tolerance = 1e-3)
    expect_equal(p_tmb$SE, p_lme4$SE, tolerance = 5e-3)
    # lme4 uses t, glmmTMB normal critical values
    expect_equal(p_tmb$CI_low, p_lme4$CI_low, tolerance = 0.02)
    expect_equal(p_tmb$CI_high, p_lme4$CI_high, tolerance = 0.02)
  }
})

test_that("glmmTMB prediction intervals for binomial and Poisson match glmer", {
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("lme4")
  m_tmb <- glmmTMB::glmmTMB(cnt ~ wt + (1 | g), family = poisson(), data = d)
  m_lme4 <- suppressMessages(lme4::glmer(cnt ~ wt + (1 | g), family = poisson(), data = d))
  expect_silent(get_predicted(m_tmb, predict = "prediction", ci = 0.95))
  p_tmb <- as.data.frame(get_predicted(m_tmb, predict = "prediction", ci = 0.95))
  p_lme4 <- as.data.frame(get_predicted(m_lme4, predict = "prediction", ci = 0.95))
  expect_equal(p_tmb$Predicted, p_lme4$Predicted, tolerance = 1e-2)
  expect_equal(p_tmb$CI_low, p_lme4$CI_low, tolerance = 1e-2)
  expect_equal(p_tmb$CI_high, p_lme4$CI_high, tolerance = 1e-2)

  m_tmb <- glmmTMB::glmmTMB(am ~ wt + (1 | g), family = binomial(), data = d)
  m_lme4 <- suppressMessages(lme4::glmer(am ~ wt + (1 | g), family = binomial(), data = d))
  p_tmb <- as.data.frame(get_predicted(m_tmb, predict = "prediction", ci = 0.95))
  p_lme4 <- as.data.frame(get_predicted(m_lme4, predict = "prediction", ci = 0.95))
  expect_equal(p_tmb$CI_low, p_lme4$CI_low, tolerance = 1e-2)
  expect_equal(p_tmb$CI_high, p_lme4$CI_high, tolerance = 1e-2)
})

test_that("glmmTMB prediction intervals warn for unsupported families", {
  skip_if_not_installed("glmmTMB")
  m <- glmmTMB::glmmTMB(cnt ~ wt + (1 | g), family = glmmTMB::nbinom2(), data = d)
  expect_warning(
    get_predicted(m, predict = "prediction", ci = 0.95),
    regex = "not supported"
  )
})

test_that("predict = 'classification' returns 0/1 for binomial glm", {
  m <- glm(am ~ wt, family = binomial(), data = d)
  out <- as.numeric(get_predicted(m, predict = "classification"))
  expect_equal(out, as.numeric(stats::fitted(m) > 0.5))
  expect_true(all(out %in% c(0, 1)))
})

test_that("get_predicted() keeps rows with missing values in new data", {
  m <- glm(am ~ wt, family = binomial(), data = d)
  nd_na <- d[1:4, ]
  nd_na$wt[2] <- NA
  out <- as.data.frame(get_predicted(m, data = nd_na, ci = 0.95))
  expect_identical(nrow(out), 4L)
  expect_true(all(is.na(out[2, ])))
  expect_false(anyNA(out[-2, ]))
})
