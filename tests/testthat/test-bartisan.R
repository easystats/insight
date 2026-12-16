skip_on_cran()
skip_if_not_installed("bartisan")
skip_if_not_installed("rstantools")

# bartisan fits forests of regression trees, so there are no coefficients to
# extract; the model is supported as a Bayesian model whose predictions are
# summaries of posterior draws.

mt <- mtcars
mt$cyl <- factor(mt$cyl)
control <- bartisan::bartisan_control(num_trees = 10, num_burn = 30, num_draws = 50)

set.seed(123)
m_gaussian <- bartisan::bartisan(
  mpg ~ wt + hp + cyl,
  data = mt,
  family = bartisan::dpm(),
  control = control
)
m_binomial <- bartisan::bartisan(
  am ~ wt + hp,
  data = mt,
  family = binomial(),
  control = control
)

model_info_flags <- function(x) {
  info <- model_info(x, verbose = FALSE)
  names(info)[vapply(info, isTRUE, logical(1))]
}


test_that("bartisan fits are supported Bayesian models without a test statistic", {
  expect_true(is_model_supported(m_gaussian))
  expect_true(is_regression_model(m_gaussian))
  expect_true(is_bayesian_model(m_gaussian))
  expect_null(find_statistic(m_gaussian))
  expect_identical(get_df(m_gaussian), Inf)
  expect_warning(
    expect_null(get_parameters(m_gaussian)),
    "can't be retrieved for objects of class `bartisan_fit`",
    fixed = TRUE
  )
})

test_that("model_info() recognizes the family of bartisan fits", {
  expect_setequal(model_info_flags(m_gaussian), c("is_linear", "is_bayesian"))
  expect_setequal(
    model_info_flags(m_binomial),
    c("is_binomial", "is_logit", "is_bayesian")
  )
  expect_identical(link_inverse(m_binomial)(0.3), stats::plogis(0.3))

  skip_if_not_installed("pscl")
  data(bioChemists, package = "pscl")
  set.seed(123)
  m_zip <- bartisan::bartisan(
    art ~ fem + kid5 + ment,
    data = bioChemists,
    family = bartisan::zi_poisson(),
    control = control
  )
  expect_setequal(
    model_info_flags(m_zip),
    c("is_count", "is_poisson", "is_zeroinf", "is_zero_inflated", "is_bayesian")
  )
})

test_that("model_info() recognizes bartisan survival models", {
  skip_if_not_installed("survival")
  fit_survival <- function(family) {
    set.seed(123)
    bartisan::bartisan(
      survival::Surv(time, status) ~ age + sex,
      data = survival::lung,
      family = family,
      control = control
    )
  }

  m <- fit_survival(bartisan::weibull_aft())
  info <- model_info(m)
  expect_true(info$is_survival)
  expect_true(info$is_censored)
  expect_identical(info$link_function, "log")
  expect_identical(find_variables(m)$response, c("time", "status"))

  # a lognormal survival time does not make a survival model linear, and the
  # predictor of every accelerated failure time family is on the scale of the
  # log survival time
  m_lognormal <- fit_survival(bartisan::lognormal_aft())
  expect_setequal(
    model_info_flags(m_lognormal),
    c("is_censored", "is_survival", "is_bayesian")
  )
  # lognormal_aft_ls() is not exported by bartisan 0.1.0
  skip_if_not("lognormal_aft_ls" %in% getNamespaceExports("bartisan"))
  m_lognormal_ls <- fit_survival(getExportedValue("bartisan", "lognormal_aft_ls")())
  expect_setequal(
    model_info_flags(m_lognormal_ls),
    c("is_censored", "is_survival", "is_bayesian")
  )
  expect_identical(model_info(m_lognormal_ls)$family, "lognormal")
  expect_identical(model_info(m_lognormal_ls)$link_function, "log")
})

test_that("find_formula() and friends work for bartisan fits", {
  expect_equal(
    find_formula(m_gaussian),
    list(conditional = mpg ~ wt + hp + cyl),
    ignore_attr = TRUE
  )
  expect_identical(
    find_variables(m_gaussian),
    list(response = "mpg", conditional = c("wt", "hp", "cyl"))
  )
  expect_identical(n_obs(m_gaussian), 32L)
  expect_identical(colnames(get_data(m_gaussian)), c("mpg", "wt", "hp", "cyl"))
  expect_equal(get_sigma(m_gaussian), stats::sigma(m_gaussian), ignore_attr = TRUE)
})

test_that("random intercepts of bartisan fits are found", {
  skip_if_not_installed("lme4")
  data(sleepstudy, package = "lme4")
  set.seed(123)
  m <- bartisan::bartisan(
    Reaction ~ Days + (1 | Subject),
    data = sleepstudy,
    family = bartisan::dpm(),
    control = control
  )

  expect_true(is_mixed_model(m))
  expect_equal(
    find_formula(m),
    list(conditional = Reaction ~ Days, random = ~ 1 | Subject),
    ignore_attr = TRUE
  )
  expect_identical(find_random(m), list(random = "Subject"))
  expect_identical(find_predictors(m), list(conditional = "Days"))
  expect_true(model_info(m)$is_mixed)
})

test_that("find_algorithm() reports the sampler settings of bartisan fits", {
  set.seed(123)
  m <- bartisan::bartisan(
    mpg ~ wt + hp,
    data = mt,
    family = bartisan::dpm(),
    control = bartisan::bartisan_control(
      num_trees = 10,
      num_burn = 30,
      num_draws = 50,
      num_thin = 2,
      chains = 2
    )
  )

  expect_identical(
    find_algorithm(m),
    list(algorithm = "sampling", chains = 2L, iterations = 130L, warmup = 30L)
  )
})

test_that("get_predicted() summarizes the posterior draws of bartisan fits", {
  # the expectation is the posterior mean of the expected response, not the
  # inverse link of the posterior mean of the linear predictor
  pred <- get_predicted(m_binomial, ci = 0.95)
  epred <- rstantools::posterior_epred(m_binomial)
  expect_equal(as.vector(pred), unname(colMeans(epred)))
  expect_equal(as.vector(pred), unname(stats::predict(m_binomial)))
  expect_identical(dim(attr(pred, "iterations")), rev(dim(epred)))

  ci <- as.data.frame(pred)
  expect_named(ci[1:4], c("Predicted", "SE", "CI_low", "CI_high"))
  expect_equal(
    ci$CI_low,
    unname(apply(epred, 2, stats::quantile, probs = 0.025)),
    ignore_attr = TRUE
  )

  expect_equal(
    as.vector(get_predicted(m_binomial, predict = "link")),
    unname(colMeans(rstantools::posterior_linpred(m_binomial)))
  )
  pred_10 <- get_predicted(m_binomial, iterations = 10)
  expect_identical(ncol(attr(pred_10, "iterations")), 10L)

  newdata <- mt[1:3, ]
  expect_equal(
    as.vector(get_predicted(m_binomial, data = newdata)),
    unname(colMeans(rstantools::posterior_epred(m_binomial, newdata = newdata)))
  )
})

test_that("get_predicted() resolves and passes on arguments for bartisan fits", {
  # `type`, `newdata`, and the aliases of `predict` work as for other models
  expect_identical(
    get_predicted(m_binomial, predict = NULL, type = "link"),
    get_predicted(m_binomial, predict = "link")
  )
  expect_identical(
    get_predicted(m_binomial, predict = "response"),
    get_predicted(m_binomial)
  )
  set.seed(123)
  pred <- get_predicted(m_binomial, predict = "predicted")
  set.seed(123)
  expect_equal(
    as.vector(pred),
    unname(colMeans(rstantools::posterior_predict(m_binomial)))
  )
  newdata <- mt[1:3, ]
  expect_identical(
    get_predicted(m_binomial, newdata = newdata),
    get_predicted(m_binomial, data = newdata)
  )

  # arguments of the posterior methods of bartisan, such as `offset`, are passed
  # on, as is `centrality_function`
  offset <- c(-1, 0, 1)
  expect_equal(
    as.vector(get_predicted(m_binomial, data = newdata, offset = offset)),
    unname(colMeans(
      rstantools::posterior_epred(m_binomial, newdata = newdata, offset = offset)
    ))
  )
  expect_equal(
    as.vector(get_predicted(m_binomial, centrality_function = stats::median)),
    unname(apply(rstantools::posterior_epred(m_binomial), 2, stats::median))
  )
})

test_that("get_predicted() returns probabilities by category for ordinal bartisan fits", {
  skip_if_not_installed("MASS")
  data(housing, package = "MASS")
  set.seed(123)
  m <- bartisan::bartisan(
    Sat ~ Infl + Type + Cont,
    data = housing,
    weights = Freq,
    family = bartisan::ordinal(),
    control = control
  )

  expect_true(model_info(m)$is_ordinal)
  pred <- as.data.frame(get_predicted(m, ci = 0.95))
  expect_identical(nrow(pred), 3L * nrow(housing))
  expect_identical(unique(pred$Response), c("Low", "Medium", "High"))
  epred <- rstantools::posterior_epred(m)
  expect_equal(pred$Predicted, as.vector(apply(epred, c(2, 3), mean)))
})
