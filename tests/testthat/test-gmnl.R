skip_if_not_installed("gmnl")
skip_if_not_installed("mlogit")
skip_if_not_installed("MASS")

data(housing, package = "MASS")

dat <<- mlogit::mlogit.data(housing, choice = "Sat", shape = "wide")
void <- capture.output(
  m1 <- gmnl::gmnl(Sat ~ Infl + Type + Cont | 1, data = dat, model = "smnl", R = 100)
)

test_that("model_info", {
  expect_false(model_info(m1)$is_ordinal)
  expect_true(model_info(m1)$is_multinomial)
})

test_that("find_predictors", {
  expect_identical(find_predictors(m1), list(conditional = c("Infl", "Type", "Cont")))
  expect_identical(
    find_predictors(m1, flatten = TRUE),
    c("Infl", "Type", "Cont")
  )
  expect_null(find_predictors(m1, effects = "random"))
})

test_that("find_response", {
  expect_identical(find_response(m1), "Sat")
})

test_that("link_inverse", {
  expect_equal(link_inverse(m1)(0.2), plogis(0.2), tolerance = 1e-5)
})

test_that("get_data", {
  expect_equal(nrow(get_data(m1, verbose = FALSE)), 216)
  expect_equal(colnames(get_data(m1, verbose = FALSE)), c("Sat", "Infl", "Type", "Cont"))
})

test_that("find_formula", {
  expect_length(find_formula(m1), 1)
})

test_that("find_terms", {
  expect_equal(
    find_terms(m1),
    list(
      response = "Sat",
      conditional = c("Infl", "Type", "Cont", "1")
    )
  )
  expect_equal(
    find_terms(m1, flatten = TRUE),
    c("Sat", "Infl", "Type", "Cont", "1")
  )
})

test_that("n_obs", {
  expect_equal(n_obs(m1), 72)
})

test_that("find_variables", {
  expect_equal(
    find_variables(m1),
    list(
      response = "Sat",
      conditional = c("Infl", "Type", "Cont")
    )
  )
  expect_equal(
    find_variables(m1, flatten = TRUE),
    c("Sat", "Infl", "Type", "Cont")
  )
})


test_that("linkfun", {
  expect_false(is.null(link_function(m1)))
})

test_that("is_multivariate", {
  expect_false(is_multivariate(m1))
})

test_that("find_statistic", {
  expect_identical(find_statistic(m1), "z-statistic")
})

test_that("get_statistic and parameters, model with interaction", {
  skip_if_not_installed("mlogit", minimum_version = "1.1-0")
  data("Electricity", package = "mlogit")
  electr <- mlogit::mlogit.data(
    Electricity,
    id.var = "id",
    choice = "choice",
    varying = 3:26,
    shape = "wide",
    sep = ""
  )
  void <- capture.output(
    m2 <- gmnl::gmnl( # nolint: implicit_assignment_linter.
      choice ~ pf + cl + loc + wk + tod + seas + pf:cl | 0,
      data = electr,
      model = "mnl"
    )
  )
  ct <- summary(m2)$CoefTable
  out <- get_statistic(m2)
  expect_identical(out$Parameter, rownames(ct))
  expect_equal(out$Statistic, unname(ct[, 3]), tolerance = 1e-4)
  expect_identical(attr(out, "statistic"), "z-statistic")
  expect_true("pf:cl" %in% find_parameters(m2, flatten = TRUE))
  expect_equal(get_parameters(m2)$Estimate, unname(ct[, 1]), tolerance = 1e-4)
})

test_that("get_statistic() keeps alternative-specific constants", {
  data("Electricity", package = "mlogit")
  electr <- mlogit::mlogit.data(
    Electricity,
    id.var = "id",
    choice = "choice",
    varying = 3:26,
    shape = "wide",
    sep = ""
  )
  void <- capture.output(
    m3 <- gmnl::gmnl( # nolint: implicit_assignment_linter.
      choice ~ pf + cl + loc + wk + tod + seas,
      data = electr,
      model = "mnl"
    )
  )
  ct <- summary(m3)$CoefTable
  out <- get_statistic(m3)
  expect_identical(nrow(out), 9L)
  expect_identical(out$Parameter, get_parameters(m3)$Parameter)
  expect_identical(out$Parameter, find_parameters(m3, flatten = TRUE))
  expect_identical(out$Parameter[1:3], c("2:(intercept)", "3:(intercept)", "4:(intercept)"))
  expect_equal(out$Statistic, unname(ct[, 3]), tolerance = 1e-4)
})
