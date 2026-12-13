skip_on_cran()
skip_on_os("mac") # error: FreeADFunObject
skip_if_not_installed("TMB")
skip_if_not_installed("glmmTMB")
skip_if_not_installed("lme4")
skip_if_not_installed("performance")

# Validation of the distribution-specific variance of glmmTMB families, see
# https://github.com/easystats/insight/issues/889. Each test uses a case with
# a known answer: a limit in which the family reduces to a family that is
# already validated, a closed-form value, or moments of simulated data.

dist_var <- function(m) {
  suppressWarnings(get_variance(m, verbose = FALSE))$var.distribution
}

# mean of the null model, exp(b0 + 0.5 * var(random intercept))
null_mean <- function(m) {
  m0 <- null_model(m, verbose = FALSE)
  re <- glmmTMB::VarCorr(m0)$cond
  exp(unname(glmmTMB::fixef(m0)$cond[1]) + 0.5 * sum(vapply(re, function(i) i[1, 1], numeric(1))))
}

# random draws from a zero-truncated Poisson or negative binomial distribution
rtrunc <- function(n, mu, size = NULL) {
  if (is.null(size)) {
    stats::qpois(stats::runif(n, stats::ppois(0, mu), 1), mu)
  } else {
    stats::qnbinom(stats::runif(n, stats::pnbinom(0, mu = mu, size = size), 1), mu = mu, size = size)
  }
}

# grouped data with a random intercept
sim_data <- function(n = 1200, n_groups = 40, sd_re = 0.15, seed = 1) {
  set.seed(seed)
  g <- gl(n_groups, n / n_groups)
  x <- stats::rnorm(n)
  list(
    data = data.frame(x = x, g = g),
    eta = function(b0, b1) b0 + b1 * x + stats::rnorm(n_groups, 0, sd_re)[g]
  )
}


test_that("get_variance, lognormal matches a Gaussian model of log(y)", {
  # glmmTMB parameterizes the mean mu and the SD sigma of the response, so that
  # the variance of the latent normal distribution is log(1 + sigma^2 / mu^2)
  sim <- sim_data(sd_re = 0.1)
  d <- sim$data
  mu <- exp(sim$eta(1.5, 0.1))
  s2 <- log(1 + 2.7^2 / mu^2)
  d$y <- stats::rlnorm(nrow(d), log(mu) - s2 / 2, sqrt(s2))
  d$ly <- log(d$y)
  m <- glmmTMB::glmmTMB(y ~ x + (1 | g), family = glmmTMB::lognormal(), data = d)
  m_log <- lme4::lmer(ly ~ x + (1 | g), data = d)

  # closed form: log(1 + sigma^2 / mu^2) at the mean of the null model
  expect_equal(
    dist_var(m),
    log1p(stats::sigma(m)^2 / null_mean(m)^2),
    tolerance = 1e-4
  )
  # residual variance of log(y)
  expect_equal(dist_var(m), dist_var(m_log), tolerance = 0.05)
  expect_equal(dist_var(m_log), mean(s2), tolerance = 0.1)
  # R2 is close to the one of the Gaussian model of log(y)
  r2 <- performance::r2_nakagawa(m, verbose = FALSE)
  r2_log <- performance::r2_nakagawa(m_log, verbose = FALSE)
  expect_lt(abs(r2$R2_marginal - r2_log$R2_marginal), 0.03)
  expect_lt(abs(r2$R2_conditional - r2_log$R2_conditional), 0.05)
})


test_that("get_variance, genpois approaches the Poisson model", {
  sim <- sim_data()
  d <- sim$data
  d$y <- stats::rpois(nrow(d), exp(sim$eta(1, 0.3)))
  m_gp <- glmmTMB::glmmTMB(y ~ x + (1 | g), family = glmmTMB::genpois(), data = d)
  m_pois <- glmmTMB::glmmTMB(y ~ x + (1 | g), family = poisson(), data = d)
  # Poisson data, dispersion near 1
  expect_equal(stats::sigma(m_gp), 1, tolerance = 0.1)
  expect_equal(dist_var(m_gp), dist_var(m_pois), tolerance = 0.1)
  # Var(y) = sigma * mu, so the lognormal approximation is log(1 + sigma / mu)
  expect_equal(dist_var(m_gp), log1p(stats::sigma(m_gp) / null_mean(m_gp)), tolerance = 1e-4)
  # larger dispersion gives a larger variance
  d$y2 <- d$y + stats::rpois(nrow(d), 2 * d$y)
  m_gp2 <- glmmTMB::glmmTMB(y2 ~ x + (1 | g), family = glmmTMB::genpois(), data = d)
  expect_gt(stats::sigma(m_gp2), 2)
  expect_equal(dist_var(m_gp2), log1p(stats::sigma(m_gp2) / null_mean(m_gp2)), tolerance = 1e-4)
})


test_that("zero-truncated moments match simulated data", {
  set.seed(2)
  n <- 2e6
  # Poisson
  mu <- 2.5
  out <- .moments_zero_truncated(mu, v = mu, p0 = exp(-mu))
  y <- rtrunc(n, mu)
  expect_equal(out$mean, mean(y), tolerance = 1e-3)
  expect_equal(out$variance, stats::var(y), tolerance = 1e-2)
  # glmmTMB's own variance function
  expect_equal(out$variance, glmmTMB::truncated_poisson()$variance(mu), tolerance = 1e-8)
  # negative binomial, quadratic and linear parameterization
  theta <- 2
  out <- .moments_zero_truncated(mu, v = mu * (1 + mu / theta), p0 = (1 + mu / theta)^-theta)
  y <- rtrunc(n, mu, size = theta)
  expect_equal(out$mean, mean(y), tolerance = 1e-3)
  expect_equal(out$variance, stats::var(y), tolerance = 1e-2)
  expect_equal(out$variance, glmmTMB::truncated_nbinom2()$variance(mu, theta), tolerance = 1e-8)
  phi <- 1.5
  out <- .moments_zero_truncated(mu, v = mu * (1 + phi), p0 = (1 + phi)^(-mu / phi))
  y <- rtrunc(n, mu, size = mu / phi)
  expect_equal(out$mean, mean(y), tolerance = 1e-3)
  expect_equal(out$variance, stats::var(y), tolerance = 1e-2)
})


test_that("get_variance, truncated families approach the untruncated families", {
  # large mean: negligible truncation, no zeros, so that the zero part is ~0
  sim <- sim_data(seed = 3)
  d <- sim$data
  mu <- exp(sim$eta(2.7, 0.1))
  d_pois <- d
  d_pois$y <- stats::rpois(nrow(d), mu)
  d_nb2 <- d
  d_nb2$y <- stats::rnbinom(nrow(d), mu = mu, size = 5)
  d_nb1 <- d
  d_nb1$y <- stats::rnbinom(nrow(d), mu = mu, size = mu / 2)
  d_pois <- d_pois[d_pois$y > 0, ]
  d_nb2 <- d_nb2[d_nb2$y > 0, ]
  d_nb1 <- d_nb1[d_nb1$y > 0, ]

  fit <- function(family, data, zi = ~0) {
    suppressWarnings(glmmTMB::glmmTMB(y ~ x + (1 | g), ziformula = zi, family = family, data = data))
  }
  cases <- list(
    list(d_pois, poisson(), glmmTMB::truncated_poisson()),
    list(d_nb2, glmmTMB::nbinom2(), glmmTMB::truncated_nbinom2())
  )
  for (case in cases) {
    ref <- dist_var(fit(case[[2]], case[[1]]))
    # without a zero part
    expect_equal(dist_var(fit(case[[3]], case[[1]])), ref, tolerance = 0.05)
    # with a zero part that is estimated near zero
    m_zi <- fit(case[[3]], case[[1]], zi = ~1)
    expect_lt(stats::plogis(glmmTMB::fixef(m_zi)$zi[[1]]), 0.01)
    expect_equal(dist_var(m_zi), ref, tolerance = 0.05)
  }

  # nbinom1: Var(y) = mu * (1 + phi), so the lognormal approximation is
  # log(1 + (1 + phi) / mu)
  for (zi in list(~0, ~1)) {
    m <- fit(glmmTMB::truncated_nbinom1(), d_nb1, zi = zi)
    expect_equal(dist_var(m), log1p((1 + stats::sigma(m)) / null_mean(m)), tolerance = 0.02)
  }
})


test_that("get_variance, hurdle and zero-inflated models match simulated moments", {
  # The distribution variance is log(1 + Var(y) / E(y)^2) of the full response,
  # evaluated for the null model. For weak covariate and random effects, this
  # is the same as the value from the simulated response.
  n <- 3000
  p <- 0.3
  sim <- sim_data(n = n, n_groups = 50, sd_re = 0.1, seed = 4)
  d <- sim$data
  mu <- exp(sim$eta(1.2, 0.05))
  structural_zero <- stats::rbinom(n, 1, p) == 1
  empirical <- function(y) log1p(stats::var(y) / mean(y)^2)
  fit <- function(family, y) {
    d$y <- y
    suppressWarnings(glmmTMB::glmmTMB(y ~ x + (1 | g), ziformula = ~1, family = family, data = d))
  }

  # truncated Poisson
  y <- ifelse(structural_zero, 0, rtrunc(n, mu))
  expect_equal(dist_var(fit(glmmTMB::truncated_poisson(), y)), empirical(y), tolerance = 0.05)
  # truncated negative binomial, quadratic parameterization
  y <- ifelse(structural_zero, 0, rtrunc(n, mu, size = 3))
  expect_equal(dist_var(fit(glmmTMB::truncated_nbinom2(), y)), empirical(y), tolerance = 0.05)
  # truncated negative binomial, linear parameterization
  y <- ifelse(structural_zero, 0, rtrunc(n, mu, size = mu / 1.5))
  expect_equal(dist_var(fit(glmmTMB::truncated_nbinom1(), y)), empirical(y), tolerance = 0.05)
  # zero-inflated Poisson and negative binomial
  y <- ifelse(structural_zero, 0, stats::rpois(n, mu))
  expect_equal(dist_var(fit(poisson(), y)), empirical(y), tolerance = 0.05)
  y <- ifelse(structural_zero, 0, stats::rnbinom(n, mu = mu, size = 3))
  expect_equal(dist_var(fit(glmmTMB::nbinom2(), y)), empirical(y), tolerance = 0.05)
})


test_that("get_variance, zero-inflated Poisson approaches the Poisson model", {
  # the zero-inflated model used to return log(2) for a zero-inflation of ~0
  sim <- sim_data(n = 1500, n_groups = 50, sd_re = 0.5, seed = 5)
  d <- sim$data
  d$y <- stats::rpois(nrow(d), exp(sim$eta(1.5, 0.3)))
  m_pois <- glmmTMB::glmmTMB(y ~ x + (1 | g), family = poisson(), data = d)
  m_zip <- suppressWarnings(glmmTMB::glmmTMB(y ~ x + (1 | g), ziformula = ~1, family = poisson(), data = d))
  expect_lt(stats::plogis(glmmTMB::fixef(m_zip)$zi[[1]]), 0.01)
  expect_equal(dist_var(m_zip), dist_var(m_pois), tolerance = 0.05)
  # the zero-inflated model has a larger variance than the conditional model
  d2 <- d
  d2$y[seq(1, 1500, by = 4)] <- 0
  m_zip2 <- suppressWarnings(glmmTMB::glmmTMB(y ~ x + (1 | g), ziformula = ~1, family = poisson(), data = d2))
  expect_gt(dist_var(m_zip2), dist_var(m_zip))
})


test_that("get_variance, betabinomial approaches the binomial model for a large precision", {
  sim <- sim_data(seed = 6)
  d <- sim$data
  d$n <- 20
  p <- stats::plogis(sim$eta(0, 0.5))
  d$k <- stats::rbinom(nrow(d), d$n, stats::rbeta(nrow(d), p * 5000, (1 - p) * 5000))
  m_bb <- glmmTMB::glmmTMB(cbind(k, n - k) ~ x + (1 | g), family = glmmTMB::betabinomial(), data = d)
  m_bin <- glmmTMB::glmmTMB(cbind(k, n - k) ~ x + (1 | g), family = binomial(), data = d)
  expect_gt(stats::sigma(m_bb), 500)
  expect_equal(dist_var(m_bb), dist_var(m_bin), tolerance = 0.05)
  expect_equal(dist_var(m_bin), pi^2 / (3 * 20), tolerance = 1e-4)
})


test_that("get_variance, betabinomial adds the variance of the success probability", {
  # logit(p) of a Beta(a, b) distribution has the variance trigamma(a) + trigamma(b).
  # A binomial model with an observation-level random intercept estimates the same
  # variance.
  sim <- sim_data(n = 1600, n_groups = 40, sd_re = 0.3, seed = 7)
  d <- sim$data
  d$n <- 50
  d$obs <- factor(seq_len(nrow(d)))
  phi <- 8
  p <- stats::plogis(sim$eta(0, 0.3))
  d$k <- stats::rbinom(nrow(d), d$n, stats::rbeta(nrow(d), p * phi, (1 - p) * phi))
  m_bb <- glmmTMB::glmmTMB(cbind(k, n - k) ~ x + (1 | g), family = glmmTMB::betabinomial(), data = d)
  m_olre <- suppressWarnings(glmmTMB::glmmTMB(
    cbind(k, n - k) ~ x + (1 | g) + (1 | obs),
    family = binomial(),
    data = d
  ))
  expect_equal(stats::sigma(m_bb), phi, tolerance = 0.15)
  olre_variance <- glmmTMB::VarCorr(m_olre)$cond$obs[1, 1]
  # mu is the mean of the null model, marginalized over its random intercept
  m0 <- null_model(m_bb)
  b0 <- unname(glmmTMB::fixef(m0)$cond)
  s2 <- glmmTMB::VarCorr(m0)$cond$g[1, 1]
  mu <- stats::integrate(
    function(u) stats::plogis(b0 + u) * stats::dnorm(u, 0, sqrt(s2)),
    -Inf,
    Inf
  )$value
  phi_hat <- stats::sigma(m_bb)
  beta_part <- trigamma(mu * phi_hat) + trigamma((1 - mu) * phi_hat)
  expect_equal(dist_var(m_bb), pi^2 / (3 * 50) + beta_part, tolerance = 1e-3)
  expect_equal(beta_part, olre_variance, tolerance = 0.15)
})


test_that("get_variance, conditional component of truncated families without zero-inflation equals the full model", {
  sim <- sim_data(n = 800, n_groups = 40, seed = 3)
  d <- sim$data
  mu <- exp(sim$eta(1, 0.2))
  d$y_pois <- rtrunc(nrow(d), mu)
  d$y_nb <- rtrunc(nrow(d), mu, size = 3)
  fits <- list(
    glmmTMB::glmmTMB(y_pois ~ x + (1 | g), family = glmmTMB::truncated_poisson(), data = d),
    glmmTMB::glmmTMB(y_nb ~ x + (1 | g), family = glmmTMB::truncated_nbinom2(), data = d),
    suppressWarnings(glmmTMB::glmmTMB(y_nb ~ x + (1 | g), family = glmmTMB::truncated_nbinom1(), data = d))
  )
  for (m in fits) {
    full <- get_variance(m, verbose = FALSE)
    cond <- get_variance(m, model_component = "conditional", verbose = FALSE)
    expect_true(is.finite(full$var.distribution))
    expect_equal(cond, full)
  }

  # with a zero-inflation part (hurdle), the conditional component is not
  # supported
  d$y_hurdle <- ifelse(stats::runif(nrow(d)) < 0.3, 0L, d$y_pois)
  m_hurdle <- glmmTMB::glmmTMB(
    y_hurdle ~ x + (1 | g),
    ziformula = ~x,
    family = glmmTMB::truncated_poisson(),
    data = d
  )
  expect_warning(
    v <- get_variance(m_hurdle, model_component = "conditional"),
    "only supported for",
    fixed = TRUE
  )
  expect_true(is.na(v))
  expect_true(is.finite(get_variance(m_hurdle, verbose = FALSE)$var.distribution))
})


test_that("get_variance, a modeled dispersion returns NA with a warning", {
  # with `dispformula = ~x`, sigma() is NA. Before, nbinom1, nbinom2, tweedie
  # and ordbeta models returned 0 (a conditional R2 of 1), and the other
  # families NA without a message about the cause.
  sim <- sim_data(n = 800, n_groups = 40, seed = 5)
  d <- sim$data
  mu <- exp(sim$eta(1, 0.2))
  d$y_nb <- stats::rnbinom(nrow(d), mu = mu, size = 3)
  d$y_ln <- stats::rlnorm(nrow(d), log(mu), 0.4)
  d$y_tr <- rtrunc(nrow(d), mu, size = 3)
  d$n <- 20
  d$k <- stats::rbinom(nrow(d), d$n, stats::rbeta(nrow(d), 2.4, 5.6))
  d$y_gauss <- log(mu) + stats::rnorm(nrow(d), sd = exp(0.2 * d$x))
  d$y_tw <- vapply(
    stats::rpois(nrow(d), mu),
    function(k) sum(stats::rgamma(k, shape = 2, rate = 2)),
    numeric(1)
  )
  p <- stats::plogis(log(mu) - 1)
  d$y_ob <- stats::rbeta(nrow(d), 10 * p, 10 * (1 - p))
  d$y_ob[1:20] <- 0
  d$y_ob[21:40] <- 1
  fits <- list(
    gaussian = glmmTMB::glmmTMB(y_gauss ~ x + (1 | g), dispformula = ~x, data = d),
    tweedie = glmmTMB::glmmTMB(y_tw ~ x + (1 | g), dispformula = ~x, family = glmmTMB::tweedie(), data = d),
    ordbeta = glmmTMB::glmmTMB(y_ob ~ x + (1 | g), dispformula = ~x, family = glmmTMB::ordbeta(), data = d),
    nbinom2 = glmmTMB::glmmTMB(y_nb ~ x + (1 | g), dispformula = ~x, family = glmmTMB::nbinom2(), data = d),
    genpois = glmmTMB::glmmTMB(y_nb ~ x + (1 | g), dispformula = ~x, family = glmmTMB::genpois(), data = d),
    lognormal = glmmTMB::glmmTMB(y_ln ~ x + (1 | g), dispformula = ~x, family = glmmTMB::lognormal(), data = d),
    truncated_nbinom2 = glmmTMB::glmmTMB(
      y_tr ~ x + (1 | g),
      dispformula = ~x,
      family = glmmTMB::truncated_nbinom2(),
      data = d
    ),
    betabinomial = glmmTMB::glmmTMB(
      cbind(k, n - k) ~ x + (1 | g),
      dispformula = ~x,
      family = glmmTMB::betabinomial(),
      data = d
    )
  )
  for (fam in names(fits)) {
    m <- suppressWarnings(fits[[fam]])
    expect_warning(
      v <- get_variance(m),
      # format_warning() wraps long lines
      paste0("`", fam, "`[[:space:]]+models[[:space:]]+with[[:space:]]+a[[:space:]]+modeled[[:space:]]+dispersion")
    )
    expect_true(is.na(v$var.distribution), info = fam)
  }
})


test_that("get_variance, zero-part families return NA if the null model is missing", {
  sim <- sim_data(n = 400, n_groups = 20, seed = 2)
  d <- sim$data
  d$y <- ifelse(stats::runif(nrow(d)) < 0.3, 0L, rtrunc(nrow(d), exp(sim$eta(1, 0.2))))
  m <- glmmTMB::glmmTMB(
    y ~ x + (1 | g),
    ziformula = ~x,
    family = glmmTMB::truncated_poisson(),
    data = d
  )
  args <- list(
    m,
    model_null = NULL,
    faminfo = model_info(m, verbose = FALSE),
    mu = 2,
    sig = 1,
    model_component = "full"
  )
  expect_warning(
    out <- do.call(insight:::.variance_cv2_glmmTMB, args),
    "null model could not be computed",
    fixed = TRUE
  )
  expect_identical(out, NA_real_)
  expect_silent(do.call(insight:::.variance_cv2_glmmTMB, c(args, list(verbose = FALSE))))
})


test_that("distribution variance for logit betabinomial is binomial part plus latent log-odds variance", {
  # easystats/performance#291
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  set.seed(291)
  ng <- 100
  s2 <- 0.25
  phi <- 20
  b0 <- -0.5
  ntrial <- 20
  d <- data.frame(g = factor(rep(seq_len(ng), each = 100)), n = ntrial)
  mu <- stats::plogis(b0 + rnorm(ng, 0, sqrt(s2))[d$g])
  d$y <- rbinom(nrow(d), d$n, rbeta(nrow(d), mu * phi, (1 - mu) * phi))
  m <- suppressWarnings(glmmTMB::glmmTMB(
    cbind(y, n - y) ~ 1 + (1 | g),
    data = d,
    family = glmmTMB::betabinomial()
  ))
  out <- get_variance_distribution(m, verbose = FALSE)

  # Latent residual: pi^2 / (3 * n) for the Bernoulli trials plus the variance
  # of logit(p), p ~ Beta(a, b), which is trigamma(a) + trigamma(b) with
  # a = mu * phi, b = (1 - mu) * phi (glmmTMB parameterisation). True value:
  # average of the second term over the random intercept distribution. In a
  # simulation study with phi = 20 and intercept variance 0.25, the estimate
  # was on average 9% below the true value, so the test allows 15%.
  true_variance <- pi^2 / (3 * ntrial) + stats::integrate(
    function(b) {
      mu <- stats::plogis(b0 + b)
      (trigamma(mu * phi) + trigamma((1 - mu) * phi)) * stats::dnorm(b, 0, sqrt(s2))
    },
    -8 * sqrt(s2),
    8 * sqrt(s2)
  )$value
  expect_equal(out, true_variance, tolerance = 0.15, ignore_attr = TRUE)

})

test_that("betabinomial variance of the success probability is NA without precision", {
  expect_warning(
    v <- insight:::.variance_betabinomial_overdispersion(
      model = NULL,
      model_null = NULL,
      faminfo = list(link_function = "logit"),
      phi = NA_real_,
      pmean = 0.4
    ),
    "Can't calculate"
  )
  expect_true(is.na(v))
  expect_warning(
    v <- insight:::.variance_betabinomial_overdispersion(
      model = NULL,
      model_null = NULL,
      faminfo = list(link_function = "logit"),
      phi = 10,
      pmean = NULL
    ),
    "Can't calculate"
  )
  expect_true(is.na(v))
})
