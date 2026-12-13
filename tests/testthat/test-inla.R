skip_on_cran()
skip_if_not_installed("INLA")

# silence INLA start-up and fitting output
fit_inla <- function(...) {
  suppressMessages(suppressWarnings(INLA::inla(..., silent = 2L)))
}

# draws must match the summary within Monte Carlo and approximation error,
# measured in posterior standard deviations
expect_close_to_summary <- function(p, s, tol = 0.1) {
  q <- t(apply(p, 2, quantile, probs = c(0.025, 0.975)))
  expect_lt(max(abs(colMeans(p) - s$mean) / s$sd), tol)
  expect_lt(max(abs(q[, 1] - s$`0.025quant`) / s$sd), tol)
  expect_lt(max(abs(q[, 2] - s$`0.975quant`) / s$sd), tol)
}

data(sleep)
sleep$ID <- as.numeric(sleep$ID)

m_gauss <- fit_inla(
  extra ~ group,
  data = sleep,
  control.fixed = list(mean = 0, prec = 1 / 9),
  control.compute = list(config = TRUE)
)
m_pois <- fit_inla(count ~ spray, family = "poisson", data = InsectSprays)
m_binom <- fit_inla(
  am ~ wt,
  family = "binomial",
  Ntrials = rep(1, nrow(mtcars)),
  data = mtcars,
  control.compute = list(config = TRUE)
)
m_iid <- fit_inla(
  extra ~ group + f(ID, model = "iid"),
  data = sleep,
  control.compute = list(config = TRUE)
)

test_that("is_model, is_model_supported, is_bayesian", {
  expect_true(is_model(m_gauss))
  expect_true(is_model_supported(m_gauss))
  expect_true(is_bayesian_model(m_gauss))
})

test_that("model_info", {
  info <- model_info(m_gauss)
  expect_true(info$is_bayesian)
  expect_true(info$is_linear)
  expect_identical(info$family, "gaussian")
  expect_identical(info$link_function, "identity")

  info <- model_info(m_pois)
  expect_true(info$is_poisson)
  expect_true(info$is_count)
  expect_identical(info$link_function, "log")

  info <- model_info(m_binom)
  expect_true(info$is_binomial)
  expect_true(info$is_logit)
  expect_identical(info$link_function, "logit")
})

test_that("find_formula", {
  f <- find_formula(m_gauss)
  expect_named(f, "conditional")
  expect_identical(format(f$conditional), "extra ~ group")

  f <- find_formula(m_iid)
  expect_named(f, c("conditional", "random"))
  expect_identical(format(f$conditional), "extra ~ group")
  expect_identical(format(f$random), "~1 | ID")
})

test_that("find_variables, find_response, find_predictors, find_random", {
  expect_identical(find_response(m_gauss), "extra")
  expect_identical(find_predictors(m_gauss, flatten = TRUE), "group")
  expect_identical(find_variables(m_gauss, flatten = TRUE), c("extra", "group"))
  expect_identical(
    find_variables(m_iid),
    list(response = "extra", conditional = "group", random = "ID")
  )
  expect_identical(find_random(m_iid, flatten = TRUE), "ID")
})

test_that("find_parameters", {
  expect_identical(
    find_parameters(m_gauss),
    list(conditional = c("(Intercept)", "group2"))
  )
  expect_identical(
    find_parameters(m_gauss, flatten = TRUE),
    rownames(m_gauss$summary.fixed)
  )
  expect_identical(find_parameters(m_iid)$conditional, c("(Intercept)", "group2"))
})

test_that("get_parameters, joint draws match summary.fixed", {
  set.seed(123)
  p <- get_parameters(m_gauss, iterations = 20000)
  expect_s3_class(p, "data.frame")
  expect_identical(colnames(p), c("(Intercept)", "group2"))
  expect_identical(nrow(p), 20000L)
  s <- m_gauss$summary.fixed
  expect_close_to_summary(p, s)
  # joint draws keep the posterior correlation
  expect_lt(cor(p[[1]], p[[2]]), -0.3)
  expect_identical(nrow(get_parameters(m_gauss)), 4000L)
  expect_identical(nrow(get_parameters(m_gauss, iterations = 100)), 100L)
  expect_identical(
    colnames(get_parameters(m_iid, iterations = 100)),
    c("(Intercept)", "group2")
  )
})

test_that("get_parameters, marginal draws match summary.fixed", {
  .inla_state$message_shown <- NULL
  expect_message(
    get_parameters(m_pois, iterations = 100),
    "ignore posterior correlations"
  )
  # message is shown once
  expect_silent(get_parameters(m_pois, iterations = 100))
  set.seed(123)
  p <- get_parameters(m_pois, iterations = 20000)
  s <- m_pois$summary.fixed
  expect_identical(colnames(p), rownames(s))
  expect_close_to_summary(p, s)
  p <- get_parameters(m_pois, iterations = 100, summary = TRUE)
  expect_identical(colnames(p), c("Parameter", "Estimate"))
})

test_that("get_data, get_response, n_obs", {
  expect_identical(get_data(m_gauss), sleep[, c("extra", "group")], ignore_attr = TRUE)
  expect_identical(get_response(m_gauss), sleep$extra)
  expect_identical(n_obs(m_gauss), 20L)
  expect_identical(n_obs(m_pois), nrow(InsectSprays))
  expect_named(get_data(m_iid), c("extra", "group", "ID"), ignore.order = TRUE)

  d <- sleep
  d$extra[1:2] <- NA
  m_na <- fit_inla(extra ~ group, data = d)
  expect_identical(n_obs(m_na), 18L)
})

test_that("link_function, link_inverse", {
  expect_identical(link_function(m_pois)(2), log(2))
  expect_identical(link_inverse(m_pois)(2), exp(2))
  expect_equal(link_inverse(m_binom)(0), 0.5)
  expect_identical(link_function(m_gauss)(2), 2)
})

test_that("find_algorithm, find_statistic", {
  out <- find_algorithm(m_gauss)
  expect_identical(out$algorithm, "INLA")
  expect_null(find_statistic(m_gauss))
})

test_that("get_priors", {
  out <- get_priors(m_gauss)
  expect_identical(out$Parameter, c("(Intercept)", "group2"))
  expect_identical(out$Distribution, c("uniform", "normal"))
  expect_equal(out$Scale[2], 3, tolerance = 1e-6)
  expect_identical(out$Location[2], 0)

  # INLA defaults: precision 0.001 for slopes, flat intercept
  out <- get_priors(m_pois)
  expect_identical(out$Scale[2], 1 / sqrt(0.001))
  expect_true(is.na(out$Scale[1]))

  m_prior <- fit_inla(
    extra ~ group,
    data = sleep,
    control.fixed = list(
      mean.intercept = 1,
      prec.intercept = 4,
      mean = list(default = 0, group2 = 2),
      prec = list(default = 1, group2 = 16)
    )
  )
  out <- get_priors(m_prior)
  expect_identical(out$Location, c(1, 2))
  expect_equal(out$Scale, c(0.5, 0.25))
})

test_that("clean_names, clean_parameters", {
  expect_identical(clean_names(m_gauss), c("extra", "group"))
  cp <- clean_parameters(m_gauss)
  expect_identical(cp$Parameter, c("(Intercept)", "group2"))
})
