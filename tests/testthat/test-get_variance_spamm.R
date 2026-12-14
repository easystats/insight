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
  expect_equal(
    get_variance(m)$var.random,
    get_variance(m_lme4)$var.random,
    tolerance = 0.1
  )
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
  expect_equal(out$var.distribution, 0.04748716, tolerance = 1e-3)
  expect_equal(out$var.fixed, 0.0667096, tolerance = 1e-3)

  m <- spaMM::fitme(
    cbind(incidence, size - incidence) ~ period + (1 | herd),
    data = lme4::cbpp,
    family = binomial()
  )
  expect_gt(get_variance(m)$var.distribution, 0)
})


test_that("get_variance() for spaMM models with non-gaussian random effects", {
  set.seed(1384)
  d <- data.frame(g = factor(rep(1:40, each = 10)), x = rnorm(400))
  u <- rgamma(40, shape = 4, rate = 4)
  d$y <- rpois(400, exp(0.5 + 0.3 * d$x) * u[d$g])
  m <- spaMM::fitme(
    y ~ x + (1 | g),
    data = d,
    family = poisson(),
    rand.family = Gamma(log)
  )
  # lambda is the variance of u; the linear predictor contains log(u), and
  # u ~ Gamma(shape = 1 / lambda, scale = lambda) gives Var(log(u)) = trigamma(1 / lambda)
  lambda <- spaMM::VarCorr(m)$Variance[1]
  out <- get_variance(m)
  expect_equal(out$var.random, trigamma(1 / lambda), ignore_attr = TRUE)
  expect_equal(out$var.intercept, trigamma(1 / lambda), ignore_attr = TRUE)
  expect_gt(out$var.random, lambda)

  d$z <- rbinom(400, 1, plogis(0.2 + 0.5 * d$x + rnorm(40, 0, 0.5)[d$g]))
  m <- spaMM::fitme(
    z ~ x + (1 | g),
    data = d,
    family = binomial(),
    rand.family = spaMM::Beta(logit)
  )
  expect_warning(out <- get_variance(m), "Beta(logit)", fixed = TRUE)
  expect_true(is.na(out$var.random))
  expect_silent(get_variance(m, verbose = FALSE))
})
