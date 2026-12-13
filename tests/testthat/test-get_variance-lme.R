skip_on_cran()
skip_if_not_installed("nlme")
skip_if_not_installed("lme4")

data(sleepstudy, package = "lme4")

test_that("get_variance() for lme models matches the REML fit of lmer", {
  m1 <- nlme::lme(Reaction ~ Days, random = ~ 1 | Subject, data = sleepstudy)
  m2 <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = sleepstudy)
  v1 <- get_variance(m1)
  v2 <- get_variance(m2)
  expect_named(v1, names(v2))
  expect_equal(unlist(v1), unlist(v2), tolerance = 1e-4)

  m1 <- nlme::lme(Reaction ~ Days, random = ~ Days | Subject, data = sleepstudy)
  m2 <- lme4::lmer(Reaction ~ Days + (Days | Subject), data = sleepstudy)
  v1 <- get_variance(m1)
  v2 <- get_variance(m2)
  expect_named(v1, names(v2))
  expect_equal(unlist(v1), unlist(v2), tolerance = 1e-3)
})

test_that("get_variance() for lme models returns the variance components of VarCorr()", {
  m <- nlme::lme(Reaction ~ Days, random = ~ Days | Subject, data = sleepstudy)
  vc <- nlme::VarCorr(m)
  v <- get_variance(m)
  expect_equal(unname(v$var.intercept), as.numeric(vc["(Intercept)", "Variance"]), tolerance = 1e-4)
  expect_equal(unname(v$var.slope), as.numeric(vc["Days", "Variance"]), tolerance = 1e-4)
  expect_equal(v$var.residual, m$sigma^2, tolerance = 1e-4)
  expect_equal(
    get_variance_random(m),
    get_variance(m, component = "random")$var.random,
    tolerance = 1e-8,
    ignore_attr = TRUE
  )
})
