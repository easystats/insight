skip_on_cran()

skip_if_not(getRversion() >= "4.4.0")
skip_if_not_installed("cplm")

# cplm::cpglmm doesn't work
suppressPackageStartupMessages({
  suppressWarnings(suppressMessages(library(
    cplm,
    quietly = TRUE,
    warn.conflicts = FALSE
  )))
})

data("FineRoot", package = "cplm")
m1 <- cpglmm(RLD ~ Stock + Spacing + (1 | Plant), data = FineRoot)

test_that("model_info", {
  out <- model_info(m1)
  expect_identical(out$family, "tweedie")
  expect_identical(out$link_function, "log")
  expect_true(out$is_tweedie)
  expect_false(out$is_count)
  expect_false(out$is_poisson)
  expect_false(out$is_linear)
})

test_that("model_info, link name from the link power", {
  m_log <- cpglm(RLD ~ Stock + Spacing, data = FineRoot, link = "log")
  m_zero <- cpglm(RLD ~ Stock + Spacing, data = FineRoot, link = 0)
  m_sqrt <- cpglm(RLD ~ Stock + Spacing, data = FineRoot, link = "sqrt")
  m_half <- cpglm(RLD ~ Stock + Spacing, data = FineRoot, link = 0.5)
  m_power <- cpglm(RLD ~ Stock + Spacing, data = FineRoot, link = 0.3)
  expect_identical(model_info(m_log)$link_function, "log")
  expect_identical(model_info(m_zero)$link_function, "log")
  expect_identical(model_info(m_sqrt)$link_function, "sqrt")
  expect_identical(model_info(m_half)$link_function, "sqrt")
  expect_identical(model_info(m_power)$link_function, "mu^0.3")
  expect_identical(model_info(m_log)$family, "tweedie")
  expect_false(model_info(m_log)$is_count)

  # names don't depend on the decimal mark
  withr::with_options(list(OutDec = ","), {
    expect_identical(model_info(m_half)$link_function, "sqrt")
    expect_identical(model_info(m_power)$link_function, "mu^0.3")
  })
})

test_that("get_family", {
  out <- get_family(m1)
  expect_identical(out$family, "Tweedie")
  expect_equal(out$linkinv(0.2), exp(0.2), tolerance = 1e-6)
  expect_equal(out$variance(2), 2^m1@p, tolerance = 1e-6)
})

test_that("get_family, bcplm with a predictor named p", {
  d <- FineRoot
  d$p <- as.numeric(d$Stock)
  set.seed(42)
  m_bayes <- bcplm(
    RLD ~ p + Spacing,
    data = d,
    n.iter = 200,
    tune.iter = 100,
    n.chains = 2,
    n.report = 0
  )
  # the last column holds the draws of the Tweedie power
  power <- mean(unlist(lapply(m_bayes@sims.list, function(i) i[, 5])))
  expect_equal(get_family(m_bayes)$variance(2), 2^power, tolerance = 1e-6)
})

test_that("find_predictors", {
  expect_identical(
    find_predictors(m1, effects = "all"),
    list(conditional = c("Stock", "Spacing"), random = "Plant")
  )
  expect_identical(
    find_predictors(m1, effects = "all", flatten = TRUE),
    c("Stock", "Spacing", "Plant")
  )
  expect_identical(
    find_predictors(m1, effects = "fixed"),
    list(conditional = c("Stock", "Spacing"))
  )
  expect_identical(
    find_predictors(m1, effects = "fixed", flatten = TRUE),
    c("Stock", "Spacing")
  )
  expect_identical(
    find_predictors(m1, effects = "random"),
    list(random = "Plant")
  )
  expect_identical(
    find_predictors(m1, effects = "random", flatten = TRUE),
    "Plant"
  )
})

test_that("find_random", {
  expect_identical(find_random(m1), list(random = "Plant"))
  expect_identical(find_random(m1, flatten = TRUE), "Plant")
})

test_that("find_response", {
  expect_identical(find_response(m1), "RLD")
})

test_that("get_response", {
  expect_equal(get_response(m1), FineRoot$RLD, ignore_attr = TRUE)
})


test_that("get_data", {
  expect_named(get_data(m1), c("RLD", "Stock", "Spacing", "Plant"))
  expect_named(get_data(m1, effects = "all"), c("RLD", "Stock", "Spacing", "Plant"))
  expect_named(get_data(m1, effects = "random"), "Plant")
})

test_that("find_formula", {
  expect_length(find_formula(m1), 2)
  expect_equal(
    find_formula(m1, component = "conditional"),
    list(
      conditional = as.formula("RLD ~ Stock + Spacing"),
      random = as.formula("~1 | Plant")
    ),
    ignore_attr = TRUE
  )
})

test_that("find_terms", {
  expect_identical(
    find_terms(m1),
    list(
      response = "RLD",
      conditional = c("Stock", "Spacing"),
      random = "Plant"
    )
  )
  expect_identical(
    find_terms(m1, flatten = TRUE),
    c("RLD", "Stock", "Spacing", "Plant")
  )
})


test_that("link_function", {
  expect_equal(link_function(m1)(0.2), log(0.2), tolerance = 1e-3)
})

test_that("link_inverse", {
  expect_equal(link_inverse(m1)(0.2), exp(0.2), tolerance = 1e-3)
})


test_that("find_variables", {
  expect_identical(
    find_variables(m1),
    list(
      response = "RLD",
      conditional = c("Stock", "Spacing"),
      random = "Plant"
    )
  )
  expect_identical(
    find_variables(m1, flatten = TRUE),
    c("RLD", "Stock", "Spacing", "Plant")
  )
})

test_that("get_predictors", {
  expect_identical(colnames(get_predictors(m1)), c("Stock", "Spacing"))
})

test_that("get_random", {
  expect_identical(colnames(get_random(m1)), "Plant")
})

test_that("clean_names", {
  expect_identical(clean_names(m1), c("RLD", "Stock", "Spacing", "Plant"))
})

test_that("find_parameters", {
  expect_identical(
    find_parameters(m1),
    list(
      conditional = c("(Intercept)", "StockMM106", "StockMark", "Spacing5x3"),
      random = list(Plant = "(Intercept)")
    )
  )
  expect_identical(nrow(get_parameters(m1)), 4L)
  expect_identical(
    get_parameters(m1)$Parameter,
    c("(Intercept)", "StockMM106", "StockMark", "Spacing5x3")
  )
})

test_that("is_multivariate", {
  expect_false(is_multivariate(m1))
})

test_that("get_variance", {
  skip_on_cran()
  expect_equal(
    suppressWarnings(get_variance(m1)),
    list(
      var.fixed = 0.1687617,
      var.random = 0.0002706301,
      var.residual = 0.998833,
      var.distribution = 0.998833,
      var.dispersion = 0,
      var.intercept = c(Plant = 0.0002706301)
    ),
    tolerance = 1e-3
  )
})

test_that("get_variance, Tweedie variance for every way of writing the log link", {
  skip_on_cran()
  m_log <- cpglmm(RLD ~ Stock + Spacing + (1 | Plant), data = FineRoot, link = "log")
  m_zero <- cpglmm(RLD ~ Stock + Spacing + (1 | Plant), data = FineRoot, link = 0)
  v_default <- suppressWarnings(get_variance(m1))
  v_log <- suppressWarnings(get_variance(m_log))
  v_zero <- suppressWarnings(get_variance(m_zero))
  expect_equal(v_default$var.distribution, v_zero$var.distribution, tolerance = 1e-6)
  expect_equal(v_log$var.distribution, v_zero$var.distribution, tolerance = 1e-6)

  # Nakagawa et al. 2017: log(1 + phi * mu^(p - 2)), with mu from the null model
  m_null <- cpglmm(RLD ~ 1 + (1 | Plant), data = FineRoot)
  mu <- exp(cplm::fixef(m_null) + 0.5 * cplm::VarCorr(m_null)$Plant[1])
  expect_equal(
    v_default$var.distribution,
    log1p(m1@phi * mu^(m1@p - 2)),
    tolerance = 1e-4,
    ignore_attr = TRUE
  )
  v_delta <- suppressWarnings(get_variance(m1, approximation = "delta"))
  expect_equal(
    v_delta$var.distribution,
    m1@phi * mu^(m1@p - 2),
    tolerance = 1e-4,
    ignore_attr = TRUE
  )
})

test_that("get_variance, no Tweedie variance for links other than log", {
  skip_on_cran()
  m_sqrt <- cpglmm(RLD ~ Stock + Spacing + (1 | Plant), data = FineRoot, link = "sqrt")
  expect_warning(
    get_variance(m_sqrt, component = "distribution"),
    "not yet supported"
  )
  out <- suppressWarnings(get_variance(m_sqrt, component = "distribution"))
  expect_true(is.na(out$var.distribution))
})

test_that("get_predicted, standard errors", {
  out <- as.data.frame(get_predicted(m1, ci = 0.95))
  expect_false(anyNA(out$SE))
})

test_that("find_random_slopes", {
  expect_null(find_random_slopes(m1))
})

test_that("find_statistic", {
  expect_identical(find_statistic(m1), "t-statistic")
})

unloadNamespace("cplm")
