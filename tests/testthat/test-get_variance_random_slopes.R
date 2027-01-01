skip_on_cran()
skip_if_not_installed("lme4")
skip_if_not_installed("performance")

set.seed(1)
d <- data.frame(
  g = factor(rep(1:60, each = 9)),
  time = factor(rep(1:9, 60)),
  f = factor(rep(1:3, 180)),
  x = rnorm(540),
  z = rnorm(540)
)
d$exp_z <- exp(d$z)
slopes <- matrix(rnorm(180, 0, 0.8), 60)
d$y <- 1 + 0.5 * d$x + rnorm(60)[d$g] + d$z * rnorm(60)[d$g] + rnorm(540)
d$y_f <- 2 +
  0.5 * d$x +
  rnorm(60)[d$g] +
  slopes[cbind(as.integer(d$g), as.integer(d$f))] +
  rnorm(540, 0, 0.5)

# mean random effect variance, see Johnson (2014), 10.1111/2041-210X.12225
mean_random_variance <- function(model) {
  Z <- as.matrix(lme4::getME(model, "Z"))
  Lambda <- as.matrix(lme4::getME(model, "Lambda"))
  mean(rowSums((Z %*% Lambda)^2)) * stats::sigma(model)^2
}

test_that("get_variance() includes random slopes without fixed effects", {
  models <- list(
    lme4::lmer(y ~ x + (z | g), data = d),
    lme4::lmer(y ~ x + (0 + z | g), data = d),
    lme4::lmer(y ~ x + (z || g), data = d),
    lme4::lmer(y ~ x + (log(exp_z) | g), data = d),
    lme4::lmer(y ~ 1 + (z | g), data = d),
    lme4::lmer(y_f ~ x + (f | g), data = d),
    lme4::lmer(y_f ~ x + (0 + f | g), data = d)
  )
  for (m in models) {
    expect_equal(
      get_variance(m, verbose = FALSE)$var.random,
      mean_random_variance(m),
      tolerance = 1e-5
    )
  }
  # the warning is still there
  expect_warning(get_variance(models[[1]]), regex = "Random slopes not present")
})

test_that("get_variance() uses the coding of the random slopes", {
  models <- list(
    lme4::lmer(y ~ x + z + (z | g), data = d),
    lme4::lmer(y_f ~ x + f + (0 + f | g), data = d),
    lme4::lmer(y_f ~ x + f + (f | g), data = d, contrasts = list(f = "contr.sum")),
    lme4::lmer(y_f ~ x + f + (0 + f | g), data = d, contrasts = list(f = "contr.sum"))
  )
  for (m in models) {
    expect_equal(
      expect_silent(get_variance(m))$var.random,
      mean_random_variance(m),
      tolerance = 1e-5
    )
  }
})

test_that("get_variance() for random slopes without fixed effects, nlme", {
  skip_if_not_installed("nlme")
  m_lme4 <- lme4::lmer(y ~ x + (z | g), data = d)
  m_nlme <- nlme::lme(y ~ x, random = ~ z | g, data = d)
  expect_equal(
    get_variance(m_nlme, verbose = FALSE)$var.random,
    mean_random_variance(m_lme4),
    tolerance = 1e-3
  )
})

test_that("get_variance() for covariance structures of glmmTMB", {
  skip_if_not_installed("glmmTMB")
  # all time points have the same variance
  d$y_ar <- unlist(lapply(1:60, function(i) {
    as.numeric(stats::arima.sim(list(ar = 0.8), 9))
  })) +
    rnorm(540, 0, 0.5)
  m <- glmmTMB::glmmTMB(y_ar ~ x + ar1(time + 0 | g), data = d)
  expect_equal(
    get_variance(m, verbose = FALSE)$var.random,
    glmmTMB::VarCorr(m)$cond$g[1, 1],
    tolerance = 1e-5
  )
  m1 <- glmmTMB::glmmTMB(y_f ~ x + f + (0 + f | g), data = d)
  m2 <- glmmTMB::glmmTMB(y_f ~ x + f + (f | g), data = d)
  expect_equal(
    get_variance(m1, verbose = FALSE)$var.random,
    get_variance(m2, verbose = FALSE)$var.random,
    tolerance = 1e-3
  )
  # glmmTMB has one covariance matrix for all terms of `||`
  stats::contrasts(d$f) <- "contr.sum"
  m1 <- glmmTMB::glmmTMB(y_f ~ x + (f || g), data = d)
  m2 <- glmmTMB::glmmTMB(y_f ~ x + diag(f | g), data = d)
  expect_equal(
    get_variance(m1, verbose = FALSE)$var.random,
    get_variance(m2, verbose = FALSE)$var.random,
    tolerance = 1e-5
  )
})

test_that("get_variance() uses the model matrix of each random effects term", {
  # with sum contrasts, both terms have the columns "f1" and "f2"
  set.seed(1)
  stats::contrasts(d$f) <- "contr.sum"
  d$h <- factor(sample.int(20, 540, replace = TRUE))
  slopes_h <- matrix(rnorm(60, 0, 1.2), 20)
  d$y_h <- d$y_f + slopes_h[cbind(as.integer(d$h), as.integer(d$f))]
  models <- list(
    lme4::lmer(y_f ~ x + (f | g), data = d),
    lme4::lmer(y_h ~ x + (0 + f | g) + (f | h), data = d),
    lme4::lmer(y_h ~ x + (f | h) + (0 + f | g), data = d)
  )
  for (m in models) {
    expect_equal(
      get_variance(m, verbose = FALSE)$var.random,
      mean_random_variance(m),
      tolerance = 1e-5
    )
  }
})

test_that("get_variance() uses the contrasts of random slopes, nlme", {
  skip_if_not_installed("nlme")
  set.seed(1)
  d$b <- factor(rep(0:1, 270))
  d$y_b <- 1 + rnorm(60)[d$g] + rnorm(60, 0, 1.3)[d$g] * (d$b == "1") + rnorm(540, 0, 0.5)
  m1 <- nlme::lme(y_b ~ x + b, random = ~ b | g, data = d, contrasts = list(b = "contr.sum"))
  # the warning says that the fixed effects have no factor "b"
  m2 <- suppressWarnings(
    nlme::lme(y_b ~ x, random = ~ b | g, data = d, contrasts = list(b = "contr.sum"))
  )
  Z <- cbind(1, ifelse(d$b == "0", 1, -1))
  for (m in list(m1, m2)) {
    Sigma <- matrix(nlme::getVarCov(m), 2)
    expect_equal(
      get_variance(m, verbose = FALSE)$var.random,
      mean(rowSums((Z %*% Sigma) * Z)),
      tolerance = 1e-5
    )
  }
})
