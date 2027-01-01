skip_if_not_installed("MASS")

data(housing, package = "MASS")

m1 <- MASS::polr(Sat ~ Infl + Type + Cont, data = housing, weights = Freq)

test_that("model_info", {
  expect_true(model_info(m1)$is_ordinal)
  expect_false(model_info(m1)$is_multinomial)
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
  expect_identical(nrow(get_data(m1)), 72L)
  expect_named(
    get_data(m1),
    c("Sat", "Infl", "Type", "Cont", "Freq")
  )
})

test_that("get_df", {
  expect_equal(
    get_df(m1, type = "residual"),
    df.residual(m1),
    ignore_attr = TRUE
  )
  expect_equal(
    get_df(m1, type = "normal"),
    Inf,
    ignore_attr = TRUE
  )
  expect_equal(
    get_df(m1, type = "wald"),
    df.residual(m1), # model has t-statistic
    ignore_attr = TRUE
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
  expect_identical(
    find_terms(m1),
    list(
      response = "Sat",
      conditional = c("Infl", "Type", "Cont")
    )
  )
  expect_identical(
    find_terms(m1, flatten = TRUE),
    c("Sat", "Infl", "Type", "Cont")
  )
})

test_that("n_obs", {
  expect_identical(n_obs(m1), 1681L)
})

test_that("linkfun", {
  expect_false(is.null(link_function(m1)))
})


test_that("find_parameters", {
  expect_identical(
    find_parameters(m1),
    list(
      conditional = c(
        "Intercept: Low|Medium",
        "Intercept: Medium|High",
        "InflMedium",
        "InflHigh",
        "TypeApartment",
        "TypeAtrium",
        "TypeTerrace",
        "ContHigh"
      )
    )
  )
})

test_that("get_parameters", {
  expect_equal(
    get_parameters(m1),
    data.frame(
      Parameter = c(
        "Intercept: Low|Medium",
        "Intercept: Medium|High",
        "InflMedium",
        "InflHigh",
        "TypeApartment",
        "TypeAtrium",
        "TypeTerrace",
        "ContHigh"
      ),
      Estimate = c(
        -0.4961353438375,
        0.690708290379271,
        0.566393738890106,
        1.28881906381232,
        -0.572350146429611,
        -0.366186566153346,
        -1.09101490767244,
        0.360284149947385
      ),
      stringsAsFactors = FALSE,
      row.names = NULL
    ),
    tolerance = 1e-5,
    ignore_attr = TRUE
  )
})

test_that("find_statistic", {
  expect_identical(find_statistic(m1), "t-statistic")
})

test_that("get_statistic", {
  out <- get_statistic(m1)
  cs <- coef(summary(m1))
  expect_equal(
    out$Statistic,
    cs[, 3][match(c(names(m1$zeta), names(m1$coefficients)), rownames(cs))],
    tolerance = 1e-4,
    ignore_attr = TRUE
  )
})

test_that("get_predicted", {
  p1 <- get_predicted(m1, predict = "expectation")
  p2 <- get_predicted(m1, predict = "classification")
  p3 <- get_predicted(m1, predict = NULL, type = "probs")
  p4 <- get_predicted(m1, predict = NULL, type = "class")
  expect_s3_class(p1, "get_predicted")
  expect_s3_class(p2, "get_predicted")
  expect_s3_class(p3, "get_predicted")
  expect_s3_class(p4, "get_predicted")
  expect_identical(p1, p3)
  expect_identical(p2, p4)
  expect_s3_class(p1, "data.frame")
  expect_s3_class(p2, "factor")
  expect_s3_class(p3, "data.frame")
  expect_s3_class(p4, "factor")
  expect_true(all(c("Row", "Response", "Predicted") %in% colnames(p1)))
  expect_true(all(c("Row", "Response", "Predicted") %in% colnames(p3)))

  d <- get_datagrid(m1, by = "Type", verbose = FALSE)

  p1 <- get_predicted(m1, predict = "expectation", data = d, verbose = FALSE)

  expect_named(p1, c("Row", "Type", "Response", "Predicted"))
  expect_identical(dim(p1), c(12L, 4L))
})

test_that("link functions, all methods", {
  nd <- expand.grid(
    Infl = levels(housing$Infl),
    Type = levels(housing$Type),
    Cont = levels(housing$Cont)
  )
  X <- model.matrix(~ Infl + Type + Cont, nd)[, -1]
  for (method in c("logistic", "probit", "cloglog", "loglog", "cauchit")) {
    m <- MASS::polr(
      Sat ~ Infl + Type + Cont,
      data = housing,
      weights = Freq,
      method = method,
      Hess = TRUE,
      # the default starting values fail for "cauchit"
      start = c(coef(m1), m1$zeta)
    )
    linkinv <- link_inverse(m)
    expect_equal(link_function(m)(linkinv(0.7)), 0.7, tolerance = 1e-6)
    cumulative <- t(apply(predict(m, nd, type = "probs"), 1, cumsum))[, 1:2]
    expect_equal(
      linkinv(outer(-drop(X %*% coef(m)), m$zeta, "+")),
      cumulative,
      tolerance = 1e-6,
      ignore_attr = TRUE
    )
    expect_identical(
      model_info(m)$link_function,
      if (method == "logistic") "logit" else method
    )
  }
})

test_that("get_predicted, confidence intervals include predictions for all methods", {
  nd <- unique(housing[c("Infl", "Type", "Cont")])
  for (method in c("logistic", "probit", "cloglog", "loglog", "cauchit")) {
    m <- MASS::polr(
      Sat ~ Infl + Type + Cont,
      data = housing,
      weights = Freq,
      method = method,
      Hess = TRUE,
      start = c(coef(m1), m1$zeta)
    )
    out <- as.data.frame(get_predicted(m, data = nd, ci = 0.95))
    expect_shape(out, nrow = 72L)
    expect_true(all(out$CI_low < out$Predicted))
    expect_true(all(out$CI_high > out$Predicted))
    # intervals are symmetric on the logit scale, as in `ordinal::predict.clm()`
    expect_equal(
      stats::qlogis(out$CI_high) - stats::qlogis(out$Predicted),
      stats::qlogis(out$Predicted) - stats::qlogis(out$CI_low),
      tolerance = 1e-5
    )
  }
})

test_that("link functions, svyolr", {
  skip_if_not_installed("survey")
  design <- survey::svydesign(ids = ~1, weights = ~Freq, data = housing)
  nd <- expand.grid(
    Infl = levels(housing$Infl),
    Type = levels(housing$Type),
    Cont = levels(housing$Cont)
  )
  X <- model.matrix(~ Infl + Type + Cont, nd)[, -1]
  # svyolr() has no "loglog" method for these designs
  for (method in c("logistic", "probit", "cloglog", "cauchit")) {
    m <- survey::svyolr(Sat ~ Infl + Type + Cont, design = design, method = method)
    linkinv <- link_inverse(m)
    expect_equal(link_function(m)(linkinv(0.7)), 0.7, tolerance = 1e-6)
    expect_identical(
      model_info(m)$link_function,
      if (method == "logistic") "logit" else method
    )
    # survey 4.5 fits "cloglog" with the distribution function of the "loglog"
    # link, but predicts with the "cloglog" link
    if (method == "cloglog") {
      next
    }
    cumulative <- t(apply(predict(m, newdata = nd, type = "probs"), 1, cumsum))[, 1:2]
    expect_equal(
      linkinv(outer(-drop(X %*% coef(m)[colnames(X)]), m$zeta, "+")),
      cumulative,
      tolerance = 1e-6,
      ignore_attr = TRUE
    )
  }
})

test_that("get_predicted, confidence intervals equal those of ordinal::clm()", {
  skip_if_not_installed("ordinal")
  data(wine, package = "ordinal")
  wine_grid <- unique(wine[c("temp", "contact")])
  rownames(wine_grid) <- NULL
  links <- c(
    logistic = "logit",
    probit = "probit",
    cloglog = "cloglog",
    loglog = "loglog"
  )
  for (i in names(links)) {
    m_polr <- MASS::polr(rating ~ temp + contact, data = wine, method = i, Hess = TRUE)
    m_clm <- ordinal::clm(rating ~ temp + contact, data = wine, link = links[[i]])
    # with new data, one row of new data, and the model data
    for (new_data in list(wine_grid, wine_grid[2, ], NULL)) {
      out <- as.data.frame(get_predicted(m_polr, data = new_data, ci = 0.9))
      expected <- as.data.frame(get_predicted(m_clm, data = new_data, ci = 0.9))
      expected <- merge(out[c("Row", "Response")], expected, sort = FALSE)
      for (j in c("Predicted", "SE", "CI_low", "CI_high")) {
        expect_equal(out[[j]], expected[[j]], tolerance = 1e-2, ignore_attr = TRUE)
      }
    }
  }
})

test_that("get_predicted, standard errors for user-defined covariance matrix", {
  new_data <- data.frame(
    Infl = "Low",
    Type = c("Tower", "Atrium"),
    Cont = "High",
    stringsAsFactors = FALSE
  )
  out1 <- as.data.frame(get_predicted(m1, data = new_data, ci = 0.95))
  out2 <- as.data.frame(get_predicted(
    m1,
    data = new_data,
    ci = 0.95,
    vcov = 4 * stats::vcov(m1)
  ))
  expect_equal(out2$SE, 2 * out1$SE, tolerance = 1e-6)
  # unnamed matrix
  out3 <- as.data.frame(get_predicted(
    m1,
    data = new_data,
    ci = 0.95,
    vcov = 4 * unname(stats::vcov(m1))
  ))
  expect_equal(out3$SE, 2 * out1$SE, tolerance = 1e-6)
  # `vcov_args` is no abbreviation of `vcov`
  expect_length(out1$SE, 6)
  out4 <- as.data.frame(get_predicted(
    m1,
    data = new_data,
    ci = 0.95,
    vcov_args = list(type = "HC1")
  ))
  expect_equal(out4$SE, out1$SE, tolerance = 1e-6)
  expect_warning(
    get_predicted(m1, data = new_data, ci = 0.95, vcov = matrix(1)),
    regex = "The\\s+reason\\s+was"
  )
  # list with one observation
  one_row <- list(Infl = "Low", Type = "Tower", Cont = "High")
  out5 <- as.data.frame(get_predicted(m1, data = one_row, ci = 0.95))
  expect_equal(out5$SE, out1$SE[out1$Row == 1], tolerance = 1e-6)
})

test_that("get_predicted, several confidence levels", {
  new_data <- data.frame(
    Infl = "Low",
    Type = c("Tower", "Atrium"),
    Cont = "High",
    stringsAsFactors = FALSE
  )
  out <- as.data.frame(get_predicted(m1, data = new_data, ci = c(0.8, 0.95)))
  limits <- c("CI_low_0.8", "CI_high_0.8", "CI_low_0.95", "CI_high_0.95")
  expect_true(all(c("SE", limits) %in% names(out)))
  for (i in c(0.8, 0.95)) {
    expected <- as.data.frame(get_predicted(m1, data = new_data, ci = i))
    expect_equal(out[[paste0("CI_low_", i)]], expected$CI_low, tolerance = 1e-6)
    expect_equal(out[[paste0("CI_high_", i)]], expected$CI_high, tolerance = 1e-6)
  }
})

test_that("get_predicted, missing values and na.exclude", {
  housing_na <- housing
  housing_na$Infl[c(2, 5)] <- NA
  m <- MASS::polr(
    Sat ~ Infl + Type,
    data = housing_na,
    weights = Freq,
    na.action = na.exclude,
    Hess = TRUE
  )
  out <- as.data.frame(get_predicted(m, ci = 0.95))
  expect_shape(out, nrow = 3L * nrow(housing_na))
  expect_identical(is.na(out$CI_low), out$Row %in% c(2, 5))
  expect_true(all(out$CI_low < out$Predicted & out$Predicted < out$CI_high, na.rm = TRUE))
})
