skip_on_cran()
skip_if_not_installed("fable")
skip_if_not_installed("fabletools")
skip_if_not_installed("tsibble")

set.seed(1)
d <- tsibble::tsibble(
  t = 1:60,
  x = rnorm(60),
  y = cumsum(rnorm(60)),
  index = t
)
m_tslm <- suppressMessages(fabletools::model(d, a = fable::TSLM(y ~ x + trend())))$a[[1]]
m_ets <- suppressMessages(fabletools::model(d, a = fable::ETS(y)))$a[[1]]

test_that("model_info, is_model", {
  expect_true(is_model(m_tslm))
  expect_true(is_model_supported(m_tslm))
  expect_identical(model_info(m_tslm)$family, "gaussian")
  expect_identical(model_info(m_ets)$family, "gaussian")
})

test_that("find_formula, find_response, find_predictors", {
  expect_identical(
    find_formula(m_tslm)$conditional,
    y ~ x + trend(),
    ignore_attr = TRUE
  )
  expect_identical(find_response(m_tslm), "y")
  expect_identical(find_predictors(m_tslm, flatten = TRUE), "x")
  expect_identical(find_response(m_ets), "y")
})

test_that("find_parameters, get_parameters", {
  expect_identical(
    find_parameters(m_tslm)$conditional,
    c("(Intercept)", "x", "trend()")
  )
  expect_identical(find_parameters(m_tslm)$conditional, get_parameters(m_tslm)$Parameter)
  expect_identical(find_parameters(m_ets, flatten = TRUE), c("alpha", "l[0]"))
})

test_that("get_data, n_obs, links", {
  expect_identical(nrow(get_data(m_tslm)), 60L)
  expect_true("y" %in% colnames(get_data(m_tslm)))
  expect_identical(n_obs(m_tslm), 60L)
  expect_equal(link_inverse(m_tslm)(2), 2, ignore_attr = TRUE)
  expect_equal(link_function(m_tslm)(2), 2, ignore_attr = TRUE)
})
