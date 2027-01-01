skip_if_not_installed("lme4")

data(sleepstudy, package = "lme4")
data("Penicillin", package = "lme4")
set.seed(12345)
sleepstudy$grp <- sample.int(5, size = 180, replace = TRUE)
sleepstudy$subgrp <- NA
for (i in 1:5) {
  filter_group <- sleepstudy$grp == i
  sleepstudy$subgrp[filter_group] <-
    sample.int(30, size = sum(filter_group), replace = TRUE)
}

study_data <<- sleepstudy

suppressMessages({
  fm1 <- lme4::lmer(Reaction ~ Days + (Days | Subject), study_data)
  fm2 <- lme4::lmer(Reaction ~ Days + (Days || Subject), study_data)
  fm3 <- lme4::lmer(
    Reaction ~ Days + (1 + Days || grp / subgrp) + (1 + Days | Subject),
    data = study_data
  )
  fm4 <- lme4::lmer(Reaction ~ Days + (1 | Subject), study_data)
  fm5 <- lme4::lmer(
    Reaction ~ Days + (1 | grp / subgrp) + (1 | Subject),
    data = study_data
  )
  fm6 <- lme4::lmer(diameter ~ 0 + sample + (1 | plate), data = Penicillin)
})

v1 <- suppressWarnings(get_variance(fm1))
v2 <- suppressWarnings(get_variance(fm2))
v3 <- suppressWarnings(get_variance(fm3))
v4 <- suppressWarnings(get_variance(fm4))
v5 <- suppressWarnings(get_variance(fm5))
v6 <- suppressWarnings(get_variance(fm6))

test_that("error for non-mixed", {
  skip_if_not_installed("glmmTMB")
  data(mtcars)
  expect_warning(
    get_variance(glmmTMB::glmmTMB(mpg ~ gear, data = mtcars)),
    regex = "This function only works for mixed models"
  )
  expect_silent(get_variance(
    glmmTMB::glmmTMB(mpg ~ gear, data = mtcars),
    verbose = FALSE
  ))
})

test_that("get_variance-1", {
  expect_equal(v1$var.intercept, c(Subject = 612.10016), tolerance = 1e-2)
  expect_equal(v1$var.slope, c(Subject.Days = 35.07171), tolerance = 1e-2)
})

test_that("get_variance-2", {
  expect_equal(v2$var.intercept, c(Subject = 627.56905), tolerance = 1e-2)
  expect_equal(v2$var.slope, c(Subject.Days = 35.85838), tolerance = 1e-2)
})

test_that("get_variance-3", {
  expect_equal(
    v3$var.intercept,
    c(
      subgrp.grp.1 = 0,
      Subject = 662.52047,
      grp.1 = 0
    ),
    tolerance = 1e-2
  )
  expect_equal(
    v3$var.slope,
    c(
      Subject.Days = 34.25771,
      subgrp.grp.Days = 7.88485,
      grp.Days = 0
    ),
    tolerance = 1e-2
  )
})

test_that("get_variance-4", {
  expect_equal(v4$var.intercept, c(Subject = 1378.17851), tolerance = 1e-2)
  expect_null(v4$var.slope)
})

test_that("get_variance-5", {
  expect_equal(
    v5$var.intercept,
    c(
      `subgrp:grp` = 38.76069,
      Subject = 1377.50569,
      grp = 3.32031
    ),
    tolerance = 1e-2
  )
  expect_null(v5$var.slope)
})

test_that("get_variance-6", {
  expect_equal(v6$var.intercept, c(plate = 0.71691), tolerance = 1e-2)
  expect_equal(v6$var.random, 0.71691, tolerance = 1e-2)
  expect_null(v6$var.slope)
})


# further examples

test_that("get_variance-7", {
  model <- lme4::lmer(Reaction ~ Days + (1 + Days || Subject), data = sleepstudy)
  vmodel <- get_variance(model)

  expect_equal(
    vmodel,
    list(
      var.fixed = 908.95336,
      var.random = 1649.53296,
      var.residual = 653.5835,
      var.distribution = 653.5835,
      var.dispersion = 0,
      var.intercept = c(Subject = 627.56905),
      var.slope = c(Subject.Days = 35.85838)
    ),
    tolerance = 1e-2
  )
})


test_that("get_variance, var.random includes uncorrelated random slopes", {
  # nested uncorrelated terms: VarCorr() names "subgrp.grp", ranef() "subgrp:grp"
  vc <- lme4::VarCorr(fm3)
  X <- lme4::getME(fm3, "X")
  expected <- sum(vapply(
    vc,
    function(Sigma) {
      Z <- X[, rownames(Sigma), drop = FALSE]
      mean(rowSums((Z %*% Sigma) * Z))
    },
    numeric(1)
  ))
  # fm3 is singular, so tolerance = 0 forces the computation
  expect_equal(
    get_variance_random(fm3, tolerance = 0, verbose = FALSE),
    c(var.random = expected),
    tolerance = 1e-4
  )
})


test_that("get_variance uses the estimated variances of singular models", {
  skip_if_not_installed("performance")
  d <- lme4::sleepstudy
  d$g <- factor(rep(1:5, 36))

  # the variance of `g` is zero, so both models are equivalent
  m1 <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = d)
  m2 <- suppressMessages(
    lme4::lmer(Reaction ~ Days + (1 | Subject) + (1 | g), data = d)
  )
  expect_true(performance::check_singularity(m2))
  expect_warning(
    {
      out <- get_variance(m2)
    },
    regexp = "singularity"
  )
  expect_equal(out[1:3], get_variance(m1)[1:3], tolerance = 1e-3)

  # all variances are zero
  m3 <- suppressMessages(lme4::lmer(Reaction ~ Days + (1 | g), data = d))
  expect_warning(
    {
      out <- get_variance(m3)
    },
    regexp = "Can't compute"
  )
  expect_null(out$var.random)

  # the result does not depend on the unit of the outcome
  d$seconds <- d$Reaction / 1000
  m4 <- suppressMessages(lme4::lmer(seconds ~ Days + (1 | g), data = d))
  expect_null(get_variance(m4, verbose = FALSE)$var.random)
  m5 <- suppressMessages(
    lme4::lmer(seconds ~ Days + (1 | Subject) + (1 | g), data = d)
  )
  expect_equal(
    get_variance(m5, verbose = FALSE)$var.random,
    get_variance(m1)$var.random / 1e6,
    tolerance = 1e-3
  )
})


test_that("get_variance uses the null model of singular count models", {
  skip_if_not_installed("performance")
  set.seed(1)
  d <- data.frame(id = factor(rep(1:20, each = 10)), h = factor(rep(1:5, 40)))
  d$n <- rpois(200, exp(1 + rnorm(20)[d$id]))
  m1 <- lme4::glmer(n ~ 1 + (1 | id), data = d, family = poisson())
  m2 <- suppressMessages(
    lme4::glmer(n ~ 1 + (1 | id) + (1 | h), data = d, family = poisson())
  )
  skip_if_not(performance::check_singularity(m2))
  expect_equal(
    get_variance(m2, verbose = FALSE)[c("var.random", "var.residual")],
    get_variance(m1)[c("var.random", "var.residual")],
    tolerance = 1e-3
  )
})


test_that("get_variance-8", {
  model <- lme4::lmer(Reaction ~ Days + (0 + Days || Subject), data = study_data)
  vmodel <- get_variance(model)

  expect_equal(
    vmodel,
    list(
      var.fixed = 908.95336,
      var.random = 1502.179,
      var.residual = 842.02962,
      var.distribution = 842.02962,
      var.dispersion = 0,
      var.slope = c(Subject.Days = 52.70804)
    ),
    tolerance = 1e-2
  )
})


# categorical rnd slope

test_that("get_variance-9", {
  data(sleepstudy, package = "lme4")
  sleepstudy$Days2 <- cut(sleepstudy$Days, breaks = c(-1, 3, 6, 10))
  study_data2 <<- sleepstudy

  model <- lme4::lmer(Reaction ~ Days2 + (1 + Days2 | Subject), data = study_data2)
  vmodel <- get_variance(model)

  expect_equal(
    vmodel,
    list(
      var.fixed = 807.085453556748,
      var.random = 1711.44396436951,
      var.residual = 748.811071562908,
      var.distribution = 748.811071562908,
      var.dispersion = 0,
      var.intercept = c(Subject = 663.280418978822),
      var.slope = c(
        `Subject.Days2(3,6]` = 882.364188919403,
        `Subject.Days2(6,10]` = 1415.70768194576
      ),
      cor.slope_intercept = structure(
        c(0.361173061386374, 0.331878499015884),
        dim = 2:1,
        dimnames = list(c("Days2(3,6]", "Days2(6,10]"), "Subject")
      ),
      cor.slopes = c(`Subject.Days2(3,6]-Days2(6,10]` = 0.847444720096841)
    ),
    tolerance = 1e-2
  )
})


test_that("get_variance-10", {
  model <- suppressMessages(lme4::lmer(
    Reaction ~ Days2 + (1 + Days2 || Subject),
    data = study_data2
  ))
  vmodel <- suppressWarnings(get_variance(model))

  expect_equal(
    vmodel,
    list(
      var.fixed = 807.08545355676,
      # 738.6 + 0.3 * 994.0 + 0.3 * 1545.7, see `var.intercept` and `var.slope`
      var.random = 1500.55764318603,
      var.residual = 740.875581179784,
      var.distribution = 740.875581179784,
      var.dispersion = 0,
      var.intercept = c(Subject = 738.635155172211),
      var.slope = c(
        `Subject.Days2(-1,3]` = 0,
        `Subject.Days2(3,6]` = 994.015865559888,
        `Subject.Days2(6,10]` = 1545.72576115283
      ),
      cor.slopes = c(`Subject.1.Days2(3,6]-Days2(6,10]` = 0.859480774219098)
    ),
    tolerance = 1e-2
  )
})


test_that("get_variance-11", {
  model <- lme4::lmer(Reaction ~ Days2 + (0 + Days2 | Subject), data = study_data2)
  vmodel <- get_variance(model)

  expect_equal(
    vmodel,
    list(
      var.fixed = 807.085453556794,
      var.random = 1446.13555108848,
      var.residual = 748.813858500395,
      var.distribution = 748.813858500395,
      var.dispersion = 0,
      var.slope = c(
        `Subject.Days2(-1,3]` = 663.27445659023,
        `Subject.Days2(3,6]` = 2098.24691538121,
        `Subject.Days2(6,10]` = 2722.20492158038
      ),
      cor.slopes = c(
        `Subject.Days2(-1,3]-Days2(3,6]` = 0.796453122321232,
        `Subject.Days2(-1,3]-Days2(6,10]` = 0.732956077304911,
        `Subject.Days2(3,6]-Days2(6,10]` = 0.924018087860575
      )
    ),
    tolerance = 1e-2
  )
})


test_that("get_variance-12", {
  model <- lme4::lmer(Reaction ~ Days2 + (0 + Days2 || Subject), data = study_data2)
  vmodel <- get_variance(model)

  expect_equal(
    vmodel,
    list(
      var.fixed = 807.085453556794,
      var.random = 1446.13555108848,
      var.residual = 748.813858500395,
      var.distribution = 748.813858500395,
      var.dispersion = 0,
      var.slope = c(
        `Subject.Days2(-1,3]` = 663.27445659023,
        `Subject.Days2(3,6]` = 2098.24691538121,
        `Subject.Days2(6,10]` = 2722.20492158038
      ),
      cor.slopes = c(
        `Subject.Days2(-1,3]-Days2(3,6]` = 0.796453122321232,
        `Subject.Days2(-1,3]-Days2(6,10]` = 0.732956077304911,
        `Subject.Days2(3,6]-Days2(6,10]` = 0.924018087860575
      )
    ),
    tolerance = 1e-2
  )
})


# test random slope correlation for categorical random slope

test_that("get_variance-cat_random_slope", {
  data(cake, package = "lme4")
  suppressMessages({
    m <- lme4::lmer(angle ~ temperature + (temperature | recipe), data = cake)
  })
  vc <- suppressWarnings(get_variance(m))

  expect_equal(
    vc$cor.slopes,
    c(
      `recipe.temperature.L-temperature.C` = 0.99999964,
      `recipe.temperature.Q-temperature.C` = 0.99999931,
      `recipe.temperature.L-temperature.Q` = 0.99999941,
      `recipe.temperature.L-temperature^4` = 0.99999961,
      `recipe.temperature.Q-temperature^4` = 0.99999912,
      `recipe.temperature.C-temperature^4` = 0.99999996,
      `recipe.temperature.L-temperature^5` = -0.99999977,
      `recipe.temperature.Q-temperature^5` = -0.99999849,
      `recipe.temperature.C-temperature^5` = -0.99999936,
      `recipe.temperature^4-temperature^5` = -0.99999941
    ),
    tolerance = 1e-3
  )
})

data(sleepstudy, package = "lme4")
set.seed(123)
sleepstudy$Months <- sample.int(4, nrow(sleepstudy), TRUE)
study_data3 <<- sleepstudy

m2 <- lme4::lmer(Reaction ~ Days + (0 + Days | Subject), data = study_data3)
m5 <- lme4::lmer(Reaction ~ Days + (0 + Days + Months | Subject), data = study_data3)

test_that("random effects CIs, simple slope", {
  vc <- suppressWarnings(get_variance(m2))
  expect_named(
    vc,
    c(
      "var.fixed",
      "var.random",
      "var.residual",
      "var.distribution",
      "var.dispersion",
      "var.slope"
    )
  )
})

test_that("random effects CIs, simple slope", {
  vc <- suppressWarnings(get_variance(m5))
  expect_equal(
    vc,
    list(
      var.fixed = 921.929610133035,
      var.random = 1068.04697608476,
      var.residual = 764.479364064599,
      var.distribution = 764.479364064599,
      var.dispersion = 0,
      var.slope = c(
        Subject.Days = 37.4753324942022,
        Subject.Months = 27.6430649522841
      ),
      cor.slopes = c(`Subject.Days-Months` = 0.455625778436967)
    ),
    tolerance = 1e-3,
    ignore_attr = TRUE
  )
})


test_that("random effects CIs, poly slope", {
  data(cake, package = "lme4")
  suppressMessages({
    m <- lme4::lmer(
      angle ~ poly(temp, 2) + (poly(temp, 2) | replicate) + (1 | recipe),
      data = cake
    )
  })
  vc <- suppressWarnings(get_variance(m))

  expect_equal(
    vc$cor.slopes,
    c(`replicate.poly(temp, 2)1-poly(temp, 2)2` = 0.940016422944175),
    tolerance = 1e-3,
    ignore_attr = TRUE
  )
})

test_that("fixed effects variance for rank-deficient models, #765", {
  skip_if_not_installed("glmmTMB", minimum_version = "1.1.8")
  set.seed(101)
  dd <- data.frame(
    z = rnorm(1000),
    x1 = 1:1000,
    x2 = runif(1000, 0, 10),
    re = rep(1:20, each = 50)
  )
  dd <- transform(
    dd,
    x3 = as.factor(ifelse(
      x1 <= 500,
      "Low",
      sample(c("Middle", "High"), 1000, replace = TRUE)
    ))
  )
  dd <- transform(
    dd,
    x4 = as.factor(ifelse(
      x1 > 500,
      "High",
      sample(c("Absent", "Low"), 1000, replace = TRUE)
    ))
  )
  dd <- transform(dd, z = z + re * 5)

  expect_message({
    mod_TMB <- glmmTMB::glmmTMB(
      z ~ x1 + x2 + x3 + x4 + (1 | re),
      data = dd,
      start = list(theta = 3),
      control = glmmTMB::glmmTMBControl(rank_check = "adjust")
    )
  }, regexp = "dropping columns")
  out <- get_variance_fixed(mod_TMB)
  expect_equal(out, 627.04511567, tolerance = 1e-4, ignore_attr = TRUE)
})

test_that("distribution variance for betabinomial uses the model's link", {
  skip_if_not_installed("glmmTMB")
  set.seed(123)
  d <- data.frame(
    g = factor(rep(1:15, each = 20)),
    x = rnorm(300),
    n = 20
  )
  eta <- -1 + 0.4 * d$x + rnorm(15, 0, 0.6)[d$g]
  p <- 1 - exp(-exp(eta))
  d$y <- rbinom(300, d$n, rbeta(300, p * 10, (1 - p) * 10))

  # expected value, with the inverse link stated independently of the model:
  # the binomial variance pi^2 / 6 / n of the cloglog link, plus the variance of
  # the Beta(mu * phi, (1 - mu) * phi) success probability on the cloglog scale
  # (delta method)
  expected_variance <- function(m, inverse_link) {
    b0 <- unname(glmmTMB::fixef(null_model(m))$cond)
    mu <- inverse_link(b0)
    phi <- stats::sigma(m)
    pi^2 / 6 / 20 + mu * (1 - mu) / (1 + phi) / ((1 - mu) * log(1 - mu))^2
  }

  m_cloglog <- glmmTMB::glmmTMB(
    cbind(y, n - y) ~ x + (1 | g),
    data = d,
    family = glmmTMB::betabinomial(link = "cloglog")
  )
  expect_equal(
    get_variance_distribution(m_cloglog, verbose = FALSE),
    expected_variance(m_cloglog, function(eta) 1 - exp(-exp(eta))),
    tolerance = 1e-4,
    ignore_attr = TRUE
  )
})

test_that("distribution variance does not depend on the scale of the offset, #1332", {
  skip_if_not_installed("glmmTMB")
  set.seed(1332)
  d <- data.frame(g = factor(rep(1:30, each = 10)), x = rnorm(300))
  d$expo <- exp(rnorm(300, 0, 0.7))
  re <- rnorm(30, 0, 0.5)[d$g]
  d$y <- rpois(300, d$expo * exp(0.5 + 0.4 * d$x + re))
  d$y_bin <- rbinom(300, 1, 1 - exp(-d$expo * exp(-1.5 + 0.4 * d$x + re)))

  # lambda is the mean of the expected counts of all observations, which
  # include the offset (Nakagawa et al. 2017, eq. 5.8 and 5.9)
  m0 <- glmmTMB::glmmTMB(
    y ~ 1 + (1 | g) + offset(log(expo)),
    family = poisson,
    data = d
  )
  lambda <- mean(d$expo) *
    exp(unname(glmmTMB::fixef(m0)$cond) + 0.5 * glmmTMB::VarCorr(m0)$cond$g[1])

  m1 <- glmmTMB::glmmTMB(
    y ~ x + (1 | g) + offset(log(expo)),
    family = poisson,
    data = d
  )
  m2 <- glmmTMB::glmmTMB(
    y ~ x + (1 | g) + offset(log(expo * 1000)),
    family = poisson,
    data = d
  )
  m3 <- glmmTMB::glmmTMB(
    y ~ x + (1 | g),
    offset = log(expo / 1000),
    family = poisson,
    data = d
  )
  m4 <- lme4::glmer(
    y ~ x + (1 | g) + offset(log(expo * 1000)),
    family = poisson,
    data = d
  )
  for (m in list(m1, m2, m3, m4)) {
    expect_equal(
      get_variance_distribution(m),
      log1p(1 / lambda),
      tolerance = 1e-4,
      ignore_attr = TRUE
    )
  }

  # binomial models, observation level approximation
  b1 <- glmmTMB::glmmTMB(
    y_bin ~ x + (1 | g) + offset(log(expo)),
    family = binomial(link = "cloglog"),
    data = d
  )
  b2 <- glmmTMB::glmmTMB(
    y_bin ~ x + (1 | g) + offset(log(expo * 1000)),
    family = binomial(link = "cloglog"),
    data = d
  )
  expect_equal(
    get_variance_distribution(b1, approximation = "observation_level"),
    get_variance_distribution(b2, approximation = "observation_level"),
    tolerance = 1e-4
  )
})

test_that("exact cloglog variance of beta models for extreme mu and phi, #381", {
  f <- insight:::.variance_beta_cloglog_exact
  # for small mu * phi, cloglog(Y) is log(Y) up to O(Y), so that
  # Var(g(Y)) = trigamma(mu * phi) - trigamma(phi)
  for (mu in c(1e-12, 1e-10, 1e-6)) {
    for (phi in c(0.1, 1, 10)) {
      expect_equal(f(mu, phi), trigamma(mu * phi) - trigamma(phi), tolerance = 1e-5)
    }
  }
  # reference values: composite Gauss-Legendre quadrature over t = cloglog(y) on a dense panel grid
  expect_equal(f(0.001, 1), 1e6, tolerance = 1e-3)
  expect_equal(f(0.5, 0.1), 327.75, tolerance = 1e-3)
  expect_equal(f(0.999, 0.1), 2.0881, tolerance = 1e-4)
  expect_equal(f(1 - 1e-6, 1), 1.6449, tolerance = 1e-4)
  expect_equal(f(c(0.5, 1e-10), 1), c(4.7536, 1e20), tolerance = 1e-4)
  # non-finite input returns NA
  expect_identical(f(c(NA, 0.5), 1)[1], NA_real_)
  expect_identical(f(c(0.5, 0.5), c(NaN, 1)), c(NA_real_, f(0.5, 1)))
  expect_identical(f(Inf, 1), NA_real_)
  expect_identical(f(0.5, Inf), NA_real_)
})

test_that("distribution variance for beta uses the link scale, #381", {
  skip_if_not_installed("glmmTMB")
  f <- insight:::.variance_family_beta_link

  # compare each formula with the empirical variance of g(Y), Y ~ Beta(mu, phi)
  set.seed(381)
  for (mu in c(0.2, 0.5, 0.8)) {
    for (phi in c(5, 50)) {
      y <- stats::rbeta(2e5, mu * phi, (1 - mu) * phi)
      # exact variances
      expect_equal(f(mu, phi, "logit", "trigamma"), stats::var(stats::qlogis(y)), tolerance = 0.03)
      expect_equal(f(mu, phi, "cloglog", "trigamma"), stats::var(log(-log1p(-y))), tolerance = 0.03)
    }
  }
  # delta method, large precision
  y <- stats::rbeta(2e5, 0.5 * 200, 0.5 * 200)
  expect_equal(f(0.5, 200, "logit", "delta"), stats::var(stats::qlogis(y)), tolerance = 0.05)
  expect_equal(f(0.5, 200, "cloglog", "lognormal"), stats::var(log(-log1p(-y))), tolerance = 0.05)
  # singular densities at 0 or 1
  y <- stats::rbeta(2e5, 0.8 * 2, 0.2 * 2)
  expect_equal(f(0.8, 2, "cloglog", "trigamma"), stats::var(log(-log1p(-y))), tolerance = 0.05)

  d <- data.frame(
    g = factor(rep(1:40, each = 10)),
    x = rnorm(400)
  )
  eta <- -1 + 0.5 * d$x + rnorm(40, 0, 0.5)[d$g]
  p <- 1 - exp(-exp(eta))
  d$y <- stats::rbeta(400, p * 20, (1 - p) * 20)
  m <- glmmTMB::glmmTMB(
    y ~ x + (1 | g),
    data = d,
    family = glmmTMB::beta_family(link = "cloglog")
  )
  b0 <- unname(glmmTMB::fixef(null_model(m))$cond)
  mu <- 1 - exp(-exp(b0))
  phi <- stats::sigma(m)
  expect_no_warning(out <- get_variance(m))
  expected <- mu / ((1 + phi) * (1 - mu) * log(1 - mu)^2)
  expect_equal(out$var.distribution, expected, tolerance = 1e-4, ignore_attr = TRUE)
  expect_equal(
    get_variance_distribution(m, approximation = "trigamma", verbose = FALSE),
    f(mu, phi, "cloglog", "trigamma"),
    tolerance = 1e-4,
    ignore_attr = TRUE
  )

  # logit link
  m <- glmmTMB::glmmTMB(
    y ~ x + (1 | g),
    data = d,
    family = glmmTMB::beta_family()
  )
  b0 <- unname(glmmTMB::fixef(null_model(m))$cond)
  mu <- stats::plogis(b0)
  phi <- stats::sigma(m)
  expect_equal(
    get_variance_distribution(m, verbose = FALSE),
    1 / (mu * (1 - mu) * (1 + phi)),
    tolerance = 1e-4,
    ignore_attr = TRUE
  )
  expect_equal(
    get_variance_distribution(m, approximation = "trigamma", verbose = FALSE),
    trigamma(mu * phi) + trigamma((1 - mu) * phi),
    tolerance = 1e-4,
    ignore_attr = TRUE
  )
})

test_that("get_variance errors when performance is not installed, #928", {
  real_check <- check_if_installed
  # pretend that "performance" is not installed
  local_mocked_bindings(
    check_if_installed = function(package, ...) {
      package[package == "performance"] <- "notAnInstalledPackage928"
      real_check(package, ...)
    }
  )
  expect_error(get_variance(fm4), "to check for singularity", fixed = TRUE)
  # afex::mixed() objects keep the lme4 fit in "full_model"
  m <- structure(list(full_model = fm4), class = "mixed")
  expect_error(get_variance(m), "to check for singularity", fixed = TRUE)
  skip_if_not_installed("glmmTMB")
  m <- glmmTMB::glmmTMB(Reaction ~ Days + (1 | Subject), data = study_data)
  expect_error(get_variance(m), "to check for singularity", fixed = TRUE)
  # non-mixed models keep their warning and do not need performance
  m <- glmmTMB::glmmTMB(Reaction ~ Days, data = study_data)
  expect_warning(
    expect_null(get_variance(m)),
    "This function only works for mixed models",
    fixed = TRUE
  )
})

test_that("get_variance() computes the compois distribution variance, #1127", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("lme4")

  # numerical variance of the mean-parameterized Conway-Maxwell-Poisson
  # distribution, from the pmf lambda^y / (y!)^nu (Sellers & Shmueli 2010),
  # with lambda chosen such that E(Y) = mu (Huang 2017)
  com_var <- function(mu, nu) {
    y <- 0:400
    pmf <- function(l) {
      w <- exp(y * log(l) - nu * lgamma(y + 1))
      w / sum(w)
    }
    l <- uniroot(function(l) sum(y * pmf(l)) - mu, c(1e-3, 6), tol = 1e-12)$root
    p <- pmf(l)
    sum(y^2 * p) - sum(y * p)^2
  }
  expect_equal(.variance_family_compois(3, 1), 3, tolerance = 1e-6) # Poisson
  expect_equal(.variance_family_compois(3, 1 / 0.5), com_var(3, 0.5), tolerance = 1e-6)
  expect_equal(.variance_family_compois(3, 1 / 1.3), com_var(3, 1.3), tolerance = 1e-6)
  expect_equal(.variance_family_compois(0.8, 1 / 1.5), com_var(0.8, 1.5), tolerance = 1e-6)
  # values from COMPoissonReg::dcmp(), with lambda solved for the mean
  expect_equal(.variance_family_compois(3, 1 / 0.5), 4.865854, tolerance = 1e-5)
  expect_equal(.variance_family_compois(12, 1 / 0.7), 16.82282, tolerance = 1e-5)

  set.seed(1)
  d <- data.frame(g = gl(12, 10), x = rnorm(120))
  d$y <- rpois(120, exp(0.5 + 0.3 * d$x + rnorm(12, 0, 0.3)[d$g]))
  m <- suppressWarnings(glmmTMB::glmmTMB(
    y ~ x + (1 | g),
    family = glmmTMB::compois(),
    data = d
  ))
  expect_silent(v <- get_variance(m, verbose = FALSE))
  expect_true(is.finite(v$var.distribution))
  expect_lt(v$var.distribution, 10)
  expect_true(is.finite(v$var.residual))
  v <- get_variance(m, verbose = FALSE)
  expect_false(is.na(v$var.distribution))
  expect_gt(v$var.distribution, 0)

  # independent check: Nakagawa et al. (2017), log(1 + Var(y) / mu^2), where
  # Var(y) of the CMP distribution (mean mu, nu = 1 / sigma) is obtained by
  # summing the probability mass function
  cmp_var <- function(mu, nu) {
    y <- 0:500
    moments <- function(lambda) {
      lw <- y * log(lambda) - nu * lgamma(y + 1)
      w <- exp(lw - max(lw))
      w <- w / sum(w)
      c(sum(y * w), sum(y^2 * w))
    }
    lambda <- exp(uniroot(
      function(l) log(moments(exp(l))[1]) - log(mu),
      c(-10, 10),
      tol = 1e-12
    )$root)
    mm <- moments(lambda)
    mm[2] - mm[1]^2
  }
  mu0 <- exp(
    unname(glmmTMB::fixef(null_model(m))$cond[1]) +
      0.5 * unname(get_variance_random(null_model(m), verbose = FALSE))
  )
  nu <- 1 / sigma(m)
  expect_equal(
    unname(v$var.distribution),
    log1p(cmp_var(mu0, nu) / mu0^2),
    tolerance = 1e-4
  )

  # stored values from the validation script for #1127 (exact CMP variances)
  expect_equal(
    glmmTMB::compois()$variance(c(0.5, 2, 8, 30), 1 / 0.5),
    c(0.5890, 3.0000, 14.8700, 58.9800),
    tolerance = 1e-3
  )
  expect_equal(
    vapply(c(0.5, 2, 8, 30), cmp_var, numeric(1), nu = 2),
    c(0.3966, 1.1480, 4.1290, 15.1300),
    tolerance = 1e-3
  )

  # dispersion 1 (sigma fixed to 1) is the Poisson distribution
  m1 <- suppressWarnings(glmmTMB::glmmTMB(
    y ~ x + (1 | g),
    family = glmmTMB::compois(),
    start = list(betadisp = 0),
    map = list(betadisp = factor(NA)),
    data = d
  ))
  mp <- suppressWarnings(glmmTMB::glmmTMB(
    y ~ x + (1 | g),
    family = stats::poisson(),
    data = d
  ))
  expect_equal(
    get_variance_distribution(m1, verbose = FALSE),
    get_variance_distribution(mp, verbose = FALSE),
    tolerance = 1e-3
  )

  # zero-inflated and truncated variants have no distribution variance
  expect_warning(
    v <- get_variance(
      suppressWarnings(glmmTMB::glmmTMB(
        y ~ x + (1 | g),
        ziformula = ~1,
        family = glmmTMB::compois(),
        data = d
      ))
    ),
    "`compois`",
    fixed = TRUE
  )
  expect_true(is.na(v$var.distribution))

  m <- suppressWarnings(glmmTMB::glmmTMB(
    y ~ x + (1 | g),
    family = glmmTMB::truncated_compois(),
    data = d[d$y > 0, ]
  ))
  expect_warning(v <- get_variance(m), "`truncated_compois`", fixed = TRUE)
  expect_true(is.na(v$var.distribution))

  # modeled dispersion: no single sigma, so the variance is NA (was 0)
  m <- suppressWarnings(glmmTMB::glmmTMB(
    y ~ x + (1 | g),
    dispformula = ~x,
    family = glmmTMB::compois(),
    data = d
  ))
  expect_warning(v <- get_variance(m), "dispformula", fixed = TRUE)
  expect_true(is.na(v$var.distribution))
})

test_that("distribution variance warns if the null model lacks the offset, #1332", {
  skip_if_not_installed("glmmTMB")
  set.seed(1332)
  d <- data.frame(g = factor(rep(1:30, each = 10)), x = rnorm(300))
  d$expo <- runif(300, 1, 10)
  d$y <- rpois(300, d$expo * exp(0.2 + 0.3 * d$x + rnorm(30, 0, 0.5)[d$g]))
  m <- glmmTMB::glmmTMB(y ~ x + (1 | g) + offset(log(expo)), family = poisson(), data = d)
  # a null model that dropped the offset
  m0 <- glmmTMB::glmmTMB(y ~ 1 + (1 | g), family = poisson(), data = d)
  expect_warning(
    get_variance_distribution(m, null_model = m0),
    "Could not extract the offset of the null model",
    fixed = TRUE
  )
  # no warning when the null model keeps the offset
  expect_silent(get_variance_distribution(m))
})

test_that("distribution variance of beta-binomial models does not depend on the scale of the offset, #1332", {
  skip_if_not_installed("glmmTMB")
  set.seed(1333)
  d <- data.frame(g = factor(rep(1:30, each = 20)), x = rnorm(600), n = 20)
  d$o <- rnorm(600, 0, 0.5)
  p <- stats::plogis(-0.5 + 0.3 * d$x + d$o + rnorm(30, 0, 0.4)[d$g])
  d$k <- rbinom(600, d$n, rbeta(600, p * 10, (1 - p) * 10))
  m1 <- glmmTMB::glmmTMB(
    cbind(k, n - k) ~ x + (1 | g) + offset(o),
    family = glmmTMB::betabinomial(),
    data = d
  )
  m2 <- glmmTMB::glmmTMB(
    cbind(k, n - k) ~ x + (1 | g) + offset(o + 2),
    family = glmmTMB::betabinomial(),
    data = d
  )
  expect_equal(
    get_variance_distribution(m1, verbose = FALSE),
    get_variance_distribution(m2, verbose = FALSE),
    tolerance = 1e-4,
    ignore_attr = TRUE
  )
})
