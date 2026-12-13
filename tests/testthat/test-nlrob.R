skip_if_not_installed("robustbase")

DNase1 <- subset(datasets::DNase, Run == 1)
m_nlrob <- robustbase::nlrob(
  density ~ Asym / (1 + exp((xmid - log(conc)) / scal)),
  data = DNase1,
  start = list(Asym = 3, xmid = 0, scal = 1)
)
m_nls <- stats::nls(
  density ~ Asym / (1 + exp((xmid - log(conc)) / scal)),
  data = DNase1,
  start = list(Asym = 3, xmid = 0, scal = 1)
)

test_that("is_model_supported, nls and nlrob", {
  expect_true(is_model(m_nlrob))
  expect_true(is_model_supported(m_nlrob))
  expect_true(is_model_supported(m_nls))
  expect_true("nlrob" %in% supported_models())
})

test_that("model_info, nlrob", {
  mi <- model_info(m_nlrob)
  expect_true(mi$is_linear)
  expect_false(mi$is_mixed)
  expect_false(mi$is_binomial)
  expect_identical(mi$family, "gaussian")
})

test_that("find_formula, find_response, find_predictors, nlrob", {
  expect_identical(
    find_formula(m_nlrob),
    list(conditional = density ~ Asym / (1 + exp((xmid - log(conc)) / scal))),
    ignore_attr = TRUE
  )
  expect_identical(find_response(m_nlrob), "density")
  expect_identical(find_predictors(m_nlrob), list(conditional = "conc"))
  expect_identical(
    find_variables(m_nlrob),
    list(response = "density", conditional = "conc")
  )
})

test_that("find_parameters, get_parameters, nlrob", {
  expect_identical(
    find_parameters(m_nlrob),
    list(conditional = c("Asym", "xmid", "scal"))
  )
  expect_equal(
    get_parameters(m_nlrob)$Estimate,
    unname(stats::coef(m_nlrob)),
    tolerance = 1e-4
  )
  expect_identical(get_parameters(m_nlrob)$Parameter, c("Asym", "xmid", "scal"))
})

test_that("get_data, get_response, n_obs, nlrob", {
  expect_identical(nrow(get_data(m_nlrob)), 16L)
  expect_named(get_data(m_nlrob), c("density", "conc"))
  expect_equal(get_response(m_nlrob), DNase1$density, tolerance = 1e-4)
  expect_identical(n_obs(m_nlrob), 16L)
})

test_that("get_predicted, get_residuals, get_varcov, get_sigma, nlrob", {
  expect_equal(
    as.vector(get_predicted(m_nlrob)),
    as.vector(stats::fitted(m_nlrob)),
    tolerance = 1e-4
  )
  expect_equal(
    as.vector(get_residuals(m_nlrob)),
    as.vector(stats::residuals(m_nlrob)),
    tolerance = 1e-4
  )
  expect_equal(
    get_varcov(m_nlrob),
    stats::vcov(m_nlrob),
    ignore_attr = TRUE,
    tolerance = 1e-4
  )
  expect_equal(get_sigma(m_nlrob), m_nlrob$Scale, ignore_attr = TRUE, tolerance = 1e-4)
  expect_identical(find_statistic(m_nlrob), "t-statistic")
})

test_that("nlmer is supported", {
  skip_if_not_installed("lme4")
  m_nlmer <- lme4::nlmer(
    circumference ~ SSlogis(age, Asym, xmid, scal) ~ Asym | Tree,
    datasets::Orange,
    start = c(Asym = 200, xmid = 725, scal = 350)
  )
  expect_true(is_model_supported(m_nlmer))
  expect_identical(find_response(m_nlmer), "circumference")
  expect_identical(n_obs(m_nlmer), 35L)
  expect_identical(find_parameters(m_nlmer)$nonlinear, c("Asym", "xmid", "scal"))
  expect_equal(
    as.vector(get_predicted(m_nlmer)),
    as.vector(stats::predict(m_nlmer)),
    tolerance = 1e-4
  )
})
