skip_on_cran()
skip_if_not_installed("rethinking")
skip_if_not_installed("cmdstanr")
skip_if_not_installed("posterior")
skip_if(is.null(cmdstanr::cmdstan_version(error_on_NA = FALSE)))

set.seed(123)
n <- 60
d <- data.frame(
  x = stats::rnorm(n),
  g = rep(1:3, each = n / 3)
)
d$y <- 1 + 0.5 * d$x + stats::rnorm(n)
d$s <- stats::rbinom(n, 1, stats::plogis(-0.5 + d$x))
d$k <- stats::rpois(n, exp(0.3 + 0.4 * d$x))

fit_ulam <- function(flist, data, ...) {
  out <- NULL
  utils::capture.output({
    out <- suppressMessages(suppressWarnings(rethinking::ulam(
      flist,
      data = data,
      chains = 2,
      iter = 600,
      refresh = 0,
      ...
    )))
  })
  out
}

# cmdstanr fits, stored in the "cstanfit" attribute
m_gauss <- fit_ulam(
  alist(
    y ~ dnorm(mu, sigma),
    mu <- a + b * x, # nolint: implicit_assignment_linter.
    a ~ dnorm(0, 2),
    b ~ dnorm(0, 1),
    sigma ~ dexp(1)
  ),
  d[c("y", "x")]
)

m_bern <- fit_ulam(
  alist(
    s ~ dbinom(1, p),
    logit(p) <- a[g] + b * x, # nolint: implicit_assignment_linter.
    a[g] ~ dnorm(0, 1.5),
    b ~ dnorm(0, 1)
  ),
  d[c("s", "x", "g")]
)

m_pois <- fit_ulam(
  alist(
    k ~ dpois(lambda),
    log(lambda) <- a + b * x, # nolint: implicit_assignment_linter.
    a ~ dnorm(0, 1),
    b ~ dnorm(0, 0.5)
  ),
  d[c("k", "x")]
)

# rstan fit of the same draws, as `ulam(rstanout = TRUE)` stores it in the
# "stanfit" attribute. `rstan::read_stan_csv()` cannot read the output of some
# CmdStan versions, so the tests of this model are optional.
m_pois_rstan <- tryCatch(
  {
    stan_fit <- suppressWarnings(rstan::read_stan_csv(
      attr(m_pois, "cstanfit")$output_files()
    ))
    m <- m_pois
    attr(m, "cstanfit") <- NULL
    attr(m, "stanfit") <- stan_fit
    m
  },
  error = function(e) NULL
)


test_that("model_info, ulam", {
  info <- model_info(m_gauss)
  expect_true(info$is_bayesian)
  expect_true(info$is_linear)
  expect_identical(info$family, "gaussian")
  expect_identical(info$link_function, "identity")
  expect_identical(info$n_obs, 60L)

  info <- model_info(m_bern)
  expect_true(info$is_bernoulli)
  expect_true(info$is_logit)
  expect_identical(info$link_function, "logit")

  info <- model_info(m_pois)
  expect_true(info$is_count)
  expect_true(info$is_poisson)
  expect_identical(info$link_function, "log")

  expect_true(is_bayesian_model(m_gauss))
  expect_true(is_model_supported(m_gauss))
  expect_null(find_statistic(m_gauss))
})


test_that("find_response, get_response, get_data and n_obs, ulam", {
  expect_identical(find_response(m_gauss), "y")
  expect_identical(find_response(m_bern), "s")
  expect_equal(get_response(m_gauss), d$y, ignore_attr = TRUE)
  expect_identical(n_obs(m_bern), 60L)

  out <- get_data(m_bern)
  expect_s3_class(out, "data.frame")
  expect_identical(nrow(out), 60L)
  expect_named(out, c("s", "x", "g"), ignore.order = TRUE)
})


test_that("find_parameters and get_parameters, ulam", {
  expect_identical(
    find_parameters(m_gauss),
    list(conditional = c("a", "b", "sigma"))
  )
  expect_identical(
    find_parameters(m_bern, flatten = TRUE),
    c("a[1]", "a[2]", "a[3]", "b")
  )

  out <- get_parameters(m_gauss)
  expect_named(out, c("a", "b", "sigma"))
  # 2 chains with 300 post-warmup draws each
  expect_identical(nrow(out), 600L)
  estimates <- attr(m_gauss, "cstanfit")$summary(c("a", "b", "sigma"))
  expect_equal(colMeans(out), estimates$mean, ignore_attr = TRUE, tolerance = 1e-6)

  out <- get_parameters(m_bern, summary = TRUE)
  expect_identical(out$Parameter, c("a[1]", "a[2]", "a[3]", "b"))
})


test_that("find_algorithm, ulam", {
  out <- find_algorithm(m_gauss)
  expect_identical(out$chains, 2)
  expect_identical(out$iterations, 300)
})


test_that("ulam with rstan fit", {
  skip_if(is.null(m_pois_rstan))
  expect_identical(find_parameters(m_pois_rstan), find_parameters(m_pois))
  expect_equal(
    get_parameters(m_pois_rstan),
    get_parameters(m_pois),
    ignore_attr = TRUE
  )
  expect_identical(find_algorithm(m_pois_rstan)$chains, 2L)
})
