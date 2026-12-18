skip_on_cran()
skip_if_not_installed("glmmTMB")
skip_if_not_installed("lme4")

test_that("get_predicted() gives prediction intervals for gaussian glmmTMB", {
  data(sleepstudy, package = "lme4")
  m_tmb <- glmmTMB::glmmTMB(
    Reaction ~ Days + (1 + Days | Subject),
    data = sleepstudy,
    REML = TRUE
  )
  m_lme4 <- lme4::lmer(Reaction ~ Days + (1 + Days | Subject), data = sleepstudy)
  nd <- data.frame(Days = 0:9)

  pi_tmb <- expect_silent(
    as.data.frame(get_predicted(
      m_tmb,
      data = nd,
      predict = "prediction",
      include_random = FALSE,
      ci = 0.95
    ))
  )
  ci_tmb <- as.data.frame(get_predicted(
    m_tmb,
    data = nd,
    predict = "expectation",
    include_random = FALSE,
    ci = 0.95
  ))
  pi_lme4 <- as.data.frame(get_predicted(
    m_lme4,
    data = nd,
    predict = "prediction",
    include_random = FALSE,
    ci = 0.95
  ))

  # manual: sqrt(diag(X V X') + sigma^2), with a normal critical value
  X <- cbind(1, nd$Days)
  se <- sqrt(rowSums((X %*% stats::vcov(m_tmb)$cond) * X) + sigma(m_tmb)^2)
  fit <- as.vector(X %*% glmmTMB::fixef(m_tmb)$cond)
  expect_equal(pi_tmb$SE, se, tolerance = 1e-4)
  expect_equal(pi_tmb$CI_low, fit - stats::qnorm(0.975) * se, tolerance = 1e-4)
  expect_equal(pi_tmb$CI_high, fit + stats::qnorm(0.975) * se, tolerance = 1e-4)

  # wider than the confidence interval, and close to lme4 (which uses a t
  # critical value)
  expect_true(all(pi_tmb$CI_high - pi_tmb$CI_low > ci_tmb$CI_high - ci_tmb$CI_low))
  expect_equal(pi_tmb$SE, pi_lme4$SE, tolerance = 1e-3)
  expect_equal(pi_tmb$CI_low, pi_lme4$CI_low, tolerance = 5e-3)
  expect_equal(pi_tmb$CI_high, pi_lme4$CI_high, tolerance = 5e-3)
})

test_that("get_predicted() uses the dispersion formula for prediction intervals", {
  m <- glmmTMB::glmmTMB(
    mpg ~ hp * factor(cyl),
    dispformula = ~ factor(cyl),
    data = mtcars
  )
  out <- as.data.frame(get_predicted(m, predict = "prediction", ci = 0.95))
  fit <- stats::predict(m, type = "response", se.fit = TRUE)
  sigma_obs <- stats::predict(m, type = "disp")
  se <- sqrt(fit$se.fit^2 + sigma_obs^2)
  expect_equal(out$SE, unname(se), tolerance = 1e-4)
  expect_equal(
    out$CI_high - out$CI_low,
    unname(2 * stats::qnorm(0.975) * se),
    tolerance = 1e-4
  )
})

test_that("get_predicted() keeps the warning for unsupported glmmTMB families", {
  m <- glmmTMB::glmmTMB(
    count ~ mined + (1 | site),
    family = glmmTMB::nbinom2(),
    data = glmmTMB::Salamanders
  )
  expect_warning(
    get_predicted(m, predict = "prediction", ci = 0.95),
    "not supported"
  )
})

test_that("get_predicted() glmmTMB population-level SE are vcov-based for REML and ML", {
  data(sleepstudy, package = "lme4")
  nd <- data.frame(Days = c(0, 5))
  X <- cbind(1, nd$Days)
  for (reml in c(TRUE, FALSE)) {
    m <- glmmTMB::glmmTMB(
      Reaction ~ Days + (Days | Subject),
      data = sleepstudy,
      REML = reml
    )
    out <- as.data.frame(get_predicted(
      m,
      data = nd,
      include_random = FALSE,
      ci = 0.95
    ))
    expected <- sqrt(rowSums((X %*% stats::vcov(m)$cond) * X))
    expect_equal(out$SE, expected, tolerance = 1e-4, info = paste("REML =", reml))
  }
})

test_that("REML standard errors are used for transformed predictors", {
  data(sleepstudy, package = "lme4")
  nd <- data.frame(Days = c(0, 3, 9))
  for (f in c("Reaction ~ poly(Days, 2)", "Reaction ~ log(Days + 1)")) {
    form <- stats::as.formula(paste(f, "+ (1 | Subject)"))
    m_tmb <- glmmTMB::glmmTMB(form, data = sleepstudy, REML = TRUE)
    m_lme4 <- lme4::lmer(form, data = sleepstudy)

    se_fixed <- unname(insight:::.glmmtmb_fixed_se(m_tmb, nd))
    expect_length(se_fixed, 3)
    expect_false(anyNA(se_fixed))

    out_tmb <- as.data.frame(get_predicted(
      m_tmb,
      data = nd,
      include_random = FALSE,
      ci = 0.95
    ))
    out_lme4 <- as.data.frame(get_predicted(
      m_lme4,
      data = nd,
      include_random = FALSE,
      ci = 0.95
    ))
    expect_equal(out_tmb$SE, se_fixed, tolerance = 1e-4)
    expect_equal(out_tmb$SE, out_lme4$SE, tolerance = 1e-3)
    # predict(se.fit = TRUE) of glmmTMB is smaller for REML fits
    se_predict <- unname(stats::predict(
      m_tmb,
      newdata = nd,
      se.fit = TRUE,
      re.form = NA
    )$se.fit)
    expect_true(all(out_tmb$SE > se_predict))
  }
})

test_that("prediction intervals with include_random = TRUE use the conditional SE", {
  data(sleepstudy, package = "lme4")
  nd <- sleepstudy[c(1, 11, 21, 31), c("Days", "Subject")]
  for (reml in c(TRUE, FALSE)) {
    m <- glmmTMB::glmmTMB(
      Reaction ~ Days + (1 | Subject),
      data = sleepstudy,
      REML = reml
    )
    out <- as.data.frame(get_predicted(
      m,
      data = nd,
      predict = "prediction",
      include_random = TRUE,
      ci = 0.95
    ))
    # reference: se.fit directly from glmmTMB plus the residual variance
    pr <- stats::predict(m, newdata = nd, se.fit = TRUE, re.form = NULL)
    se <- sqrt(pr$se.fit^2 + sigma(m)^2)
    expect_equal(out$SE, unname(se), tolerance = 1e-4, info = paste("REML =", reml))
    expect_equal(
      out$CI_high - out$CI_low,
      unname(2 * stats::qnorm(0.975) * se),
      tolerance = 1e-4,
      info = paste("REML =", reml)
    )
  }
})

test_that("re.form = ~0 is handled like re.form = NA for prediction intervals", {
  data(sleepstudy, package = "lme4")
  m <- glmmTMB::glmmTMB(
    Reaction ~ Days + (1 | Subject),
    data = sleepstudy,
    REML = TRUE
  )
  nd <- data.frame(Days = 0:3)
  out <- lapply(list(FALSE, NA, ~0), function(re) {
    expect_no_warning(as.data.frame(get_predicted(
      m,
      data = nd,
      predict = "prediction",
      include_random = re,
      ci = 0.95
    )))
  })
  expect_equal(out[[2]], out[[1]], tolerance = 1e-8)
  expect_equal(out[[3]], out[[1]], tolerance = 1e-8)
  X <- cbind(1, nd$Days)
  se <- sqrt(rowSums((X %*% stats::vcov(m)$cond) * X) + sigma(m)^2)
  expect_equal(out[[3]]$SE, se, tolerance = 1e-4)
})

test_that("fixed-effects SE keep one row per row of new data with missing values", {
  data(sleepstudy, package = "lme4")
  m <- glmmTMB::glmmTMB(
    Reaction ~ Days + (1 | Subject),
    data = sleepstudy,
    REML = TRUE
  )
  nd <- data.frame(Days = c(0, NA, 5, 9))
  se_fixed <- insight:::.glmmtmb_fixed_se(m, nd)
  expect_length(se_fixed, 4)
  expect_identical(unname(is.na(se_fixed)), c(FALSE, TRUE, FALSE, FALSE))
})

test_that("a factor that only appears in the random effects gives no warning", {
  data(sleepstudy, package = "lme4")
  sleepstudy$Subject <- factor(sleepstudy$Subject)
  sleepstudy$grp <- factor(rep_len(c("a", "b"), nrow(sleepstudy)))
  m <- glmmTMB::glmmTMB(
    Reaction ~ Days + grp + (1 | Subject),
    data = sleepstudy,
    contrasts = list(grp = "contr.sum")
  )
  nd <- data.frame(Days = 0:1, grp = c("a", "b"), stringsAsFactors = FALSE)
  se <- expect_no_warning(insight:::.glmmtmb_fixed_se(m, nd))
  X <- cbind(1, nd$Days, c(1, -1))
  expect_equal(unname(se), sqrt(rowSums((X %*% stats::vcov(m)$cond) * X)), tolerance = 1e-6)
})

test_that(".glmmtmb_sigma() keeps the length if no residual SD is available", {
  m <- glmmTMB::glmmTMB(mpg ~ hp, data = mtcars)
  testthat::local_mocked_bindings(
    .safe = function(...) NULL,
    get_sigma = function(...) NULL
  )
  out <- insight:::.glmmtmb_sigma(m, data = mtcars[1:3, ])
  expect_length(out, 1)
  expect_true(is.na(out))
  expect_length(sqrt(rep(0.1, 3)^2 + out^2), 3)
})
