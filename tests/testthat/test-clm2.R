skip_if_not_installed("ordinal")
skip_if_not_installed("MASS")

data(housing, package = "MASS")
m1 <- ordinal::clm2(Sat ~ Infl + Type + Cont, weights = Freq, data = housing)

test_that("model_info", {
  expect_true(model_info(m1)$is_ordinal)
  expect_false(model_info(m1)$is_multinomial)
  expect_false(model_info(m1)$is_linear)
})

test_that("find_predictors", {
  expect_identical(find_predictors(m1), list(conditional = c("Infl", "Type", "Cont")))
  expect_identical(
    find_predictors(m1, flatten = TRUE),
    c("Infl", "Type", "Cont")
  )
  expect_null(find_predictors(m1, effects = "random"))
})

test_that("find_random", {
  expect_null(find_random(m1))
})

test_that("get_random", {
  expect_warning(get_random(m1), regexp = "random effects")
})

test_that("find_response", {
  expect_identical(find_response(m1), "Sat")
})

test_that("get_response", {
  expect_equal(get_response(m1), housing$Sat)
})

test_that("get_predictors", {
  expect_equal(colnames(get_predictors(m1)), c("Infl", "Type", "Cont"))
})

test_that("link_inverse", {
  expect_equal(link_inverse(m1)(0.2), plogis(0.2), tolerance = 1e-5)
})

test_that("find_weights", {
  expect_equal(find_weights(m1), "Freq")
})

test_that("get_weights", {
  expect_equal(get_weights(m1), housing$Freq)
})

test_that("get_data", {
  expect_equal(nrow(get_data(m1)), 72)
  expect_equal(
    colnames(get_data(m1)),
    c("Sat", "Infl", "Type", "Cont", "Freq")
  )
})

test_that("find_formula", {
  expect_length(find_formula(m1), 1)
  expect_equal(
    find_formula(m1),
    list(conditional = as.formula("Sat ~ Infl + Type + Cont")),
    ignore_attr = TRUE
  )
})

test_that("find_terms", {
  expect_equal(
    find_terms(m1),
    list(
      response = "Sat",
      conditional = c("Infl", "Type", "Cont")
    )
  )
  expect_equal(
    find_terms(m1, flatten = TRUE),
    c("Sat", "Infl", "Type", "Cont")
  )
})

test_that("n_obs", {
  expect_equal(n_obs(m1), 1681)
})

test_that("linkfun", {
  expect_false(is.null(link_function(m1)))
})

test_that("linkinv", {
  expect_false(is.null(link_inverse(m1)))
})

test_that("find_parameters", {
  expect_equal(
    find_parameters(m1),
    list(
      conditional = c(
        "Low|Medium",
        "Medium|High",
        "InflMedium",
        "InflHigh",
        "TypeApartment",
        "TypeAtrium",
        "TypeTerrace",
        "ContHigh"
      )
    )
  )
  expect_equal(nrow(get_parameters(m1)), 8)
  expect_equal(
    get_parameters(m1)$Parameter,
    c(
      "Low|Medium",
      "Medium|High",
      "InflMedium",
      "InflHigh",
      "TypeApartment",
      "TypeAtrium",
      "TypeTerrace",
      "ContHigh"
    )
  )
})

test_that("is_multivariate", {
  expect_false(is_multivariate(m1))
})

test_that("find_statistic", {
  expect_identical(find_statistic(m1), "z-statistic")
})

test_that("link functions, all links", {
  data(wine, package = "ordinal")
  # predict.clm2() returns the probability of the observed category only
  nd <- merge(
    expand.grid(temp = levels(wine$temp), contact = levels(wine$contact)),
    data.frame(rating = factor(1:5, levels(wine$rating)))
  )
  cells <- nd[nd$rating == "1", ]
  X <- model.matrix(~ temp + contact, cells)[, -1]
  # no "loglog", clm2() fails with 'could not find function "gfun"'
  for (link in c("logistic", "probit", "cloglog", "cauchit")) {
    m <- ordinal::clm2(rating ~ temp + contact, data = wine, link = link)
    linkinv <- link_inverse(m)
    expect_equal(link_function(m)(linkinv(0.7)), 0.7, tolerance = 1e-6)
    probs <- matrix(predict(m, newdata = nd), nrow(cells))
    cumulative <- linkinv(outer(-drop(X %*% m$beta), m$Theta, "+"))
    # inner categories only, "ordinal" replaces infinite thresholds by large
    # finite values, which is inexact for "cauchit"
    expect_equal(
      t(apply(cumulative, 1, diff)),
      probs[, 2:4],
      tolerance = 1e-6,
      ignore_attr = TRUE
    )
    expect_identical(
      model_info(m)$link_function,
      if (link == "logistic") "logit" else link
    )
  }
})

test_that("get_predicted, fitted probabilities", {
  expect_no_warning({
    out <- get_predicted(m1)
  })
  expect_equal(as.vector(out), as.vector(fitted(m1)), tolerance = 1e-6)
  # predict() for clm2() models needs the response in the new data
  out <- get_predicted(m1, data = housing[3:6, ])
  expect_equal(as.vector(out), as.vector(fitted(m1))[3:6], tolerance = 1e-6)
  # fitted values are no linear predictors or predicted levels
  for (i in c("link", "classification")) {
    expect_warning(
      {
        out <- get_predicted(m1, predict = i)
      },
      regex = "Could not compute predictions"
    )
    expect_null(out)
  }
})
