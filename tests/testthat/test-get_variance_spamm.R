skip_on_cran()
skip_if_not_installed("spaMM")
skip_if_not_installed("lme4")
skip_if_not_installed("performance")

test_that("get_variance() for Gaussian spaMM models", {
  m <- spaMM::fitme(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  vc <- spaMM::VarCorr(m)
  out <- get_variance(m)
  expect_equal(out$var.random, vc$Variance[vc$Group == "Subject"], ignore_attr = TRUE)
  expect_equal(out$var.residual, vc$Variance[vc$Group == "Residual"], ignore_attr = TRUE)
  X <- get_modelmatrix(m)
  expect_equal(out$var.fixed, var(as.vector(X %*% spaMM::fixef(m))))
  expect_named(get_variance(m, component = "random"), "var.random")

  # close to the REML fit of lme4
  m_lme4 <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  expect_equal(out$var.fixed, get_variance(m_lme4)$var.fixed, tolerance = 1e-3)
  expect_equal(out$var.random, get_variance(m_lme4)$var.random, tolerance = 0.1)
})

test_that("get_variance() for spaMM models with random slopes", {
  m <- spaMM::fitme(Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy)
  m_lme4 <- lme4::lmer(Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy)
  expect_equal(get_variance(m)$var.random, get_variance(m_lme4)$var.random, tolerance = 0.1)
})

test_that("get_variance() for non-Gaussian spaMM models", {
  data(scotlip, package = "spaMM")
  m <- spaMM::fitme(
    cases ~ I(prop.ag / 10) + adjacency(1 | gridcode) + offset(log(expec)),
    data = scotlip,
    family = poisson(),
    adjMatrix = Nmatrix
  )
  out <- get_variance(m)
  expect_equal(out$var.random, 0.1439144, tolerance = 1e-4)
  expect_equal(out$var.distribution, 0.3823046, tolerance = 1e-3)
  expect_equal(out$var.fixed, 0.0667096, tolerance = 1e-3)

  m <- spaMM::fitme(
    cbind(incidence, size - incidence) ~ period + (1 | herd),
    data = lme4::cbpp,
    family = binomial()
  )
  expect_gt(get_variance(m)$var.distribution, 0)
})
