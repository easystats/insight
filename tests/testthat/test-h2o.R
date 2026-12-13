skip_on_cran()
skip_if_not_installed("h2o")

# start a local H2O cluster, skip if this fails (e.g., Java is not installed)
cluster_was_running <- tryCatch(
  isTRUE(suppressWarnings(h2o::h2o.clusterIsUp())),
  error = function(e) FALSE
)
if (!cluster_was_running) {
  started <- tryCatch(
    {
      suppressMessages(suppressWarnings(
        h2o::h2o.init(nthreads = 1, max_mem_size = "2G")
      ))
      TRUE
    },
    error = function(e) FALSE
  )
  skip_if(!started, "H2O cluster could not be started.")
  # shut down the cluster at the end of this file
  withr::defer(h2o::h2o.shutdown(prompt = FALSE))
}
h2o::h2o.no_progress()

d <- mtcars
d$cyl <- factor(d$cyl)
d$am <- factor(d$am)
hf <- h2o::as.h2o(d)
hf_iris <- h2o::as.h2o(iris)

# Gaussian GLM without regularization, equal to `glm()`
m_lm <- h2o::h2o.glm(
  x = c("wt", "hp", "cyl"),
  y = "mpg",
  training_frame = hf,
  lambda = 0,
  compute_p_values = TRUE,
  remove_collinear_columns = TRUE,
  seed = 1
)
r_lm <- stats::glm(mpg ~ wt + hp + cyl, data = d)

# binomial GLM
m_bin <- h2o::h2o.glm(
  x = c("wt", "hp"),
  y = "am",
  training_frame = hf,
  family = "binomial",
  lambda = 0,
  compute_p_values = TRUE,
  seed = 1
)
r_bin <- stats::glm(am ~ wt + hp, data = d, family = binomial())

# multinomial GLM
m_multi <- h2o::h2o.glm(
  x = c("Sepal.Length", "Petal.Length"),
  y = "Species",
  training_frame = hf_iris,
  family = "multinomial",
  lambda = 0,
  seed = 1
)

# Poisson GLM
m_pois <- h2o::h2o.glm(
  x = c("wt", "hp"),
  y = "carb",
  training_frame = hf,
  family = "poisson",
  lambda = 0,
  seed = 1
)

# tree models
m_gbm <- h2o::h2o.gbm(
  x = c("wt", "hp"),
  y = "am",
  training_frame = hf,
  ntrees = 5,
  min_rows = 2,
  seed = 1
)
m_gbm_reg <- h2o::h2o.gbm(
  x = c("wt", "hp", "cyl"),
  y = "mpg",
  training_frame = hf,
  ntrees = 5,
  min_rows = 2,
  seed = 1
)
m_rf <- h2o::h2o.randomForest(
  x = c("wt", "hp"),
  y = "mpg",
  training_frame = hf,
  ntrees = 5,
  seed = 1
)
m_rf_multi <- h2o::h2o.randomForest(
  x = c("Sepal.Length", "Petal.Length"),
  y = "Species",
  training_frame = hf_iris,
  ntrees = 5,
  seed = 1
)

all_models <- list(m_lm, m_bin, m_multi, m_pois, m_gbm, m_gbm_reg, m_rf, m_rf_multi)


test_that("is_model, is_model_supported", {
  for (m in all_models) {
    expect_true(is_model(m))
    expect_true(is_model_supported(m))
    expect_true(is_regression_model(m))
  }
  expect_false(is_model(hf))
})


test_that("model_info", {
  info <- model_info(m_lm)
  expect_identical(info$family, "gaussian")
  expect_identical(info$link_function, "identity")
  expect_true(info$is_linear)
  expect_false(info$is_binomial)

  info <- model_info(m_bin)
  expect_true(info$is_binomial)
  expect_true(info$is_logit)
  expect_false(info$is_multinomial)

  info <- model_info(m_multi)
  expect_true(info$is_multinomial)
  expect_false(info$is_binomial)

  info <- model_info(m_pois)
  expect_true(info$is_poisson)
  expect_true(info$is_count)
  expect_identical(info$link_function, "log")

  # classification and regression trees
  info <- model_info(m_gbm)
  expect_true(info$is_binomial)
  expect_true(info$is_logit)
  expect_false(info$is_linear)

  info <- model_info(m_gbm_reg)
  expect_false(info$is_binomial)
  expect_false(info$is_linear)

  info <- model_info(m_rf)
  expect_identical(info$family, "gaussian")
  expect_false(info$is_linear)
  expect_true(model_info(m_rf_multi)$is_multinomial)
})


test_that("find_algorithm", {
  expect_identical(find_algorithm(m_lm), list(algorithm = "IRLSM"))
  expect_identical(find_algorithm(m_gbm), list(algorithm = "GBM"))
  expect_identical(find_algorithm(m_rf), list(algorithm = "DRF"))
})


test_that("find_formula, find_response, find_predictors, find_variables", {
  expect_identical(find_response(m_lm), "mpg")
  expect_identical(find_response(m_bin), "am")
  expect_identical(find_response(m_multi), "Species")

  f <- find_formula(m_lm)
  expect_named(f, "conditional")
  # h2o orders predictors as the columns of the training frame
  expect_identical(
    deparse(f$conditional),
    "mpg ~ cyl + hp + wt"
  )
  expect_identical(
    deparse(find_formula(m_bin)$conditional),
    "am ~ hp + wt"
  )

  expect_identical(
    find_predictors(m_lm),
    list(conditional = c("cyl", "hp", "wt"))
  )
  expect_identical(find_predictors(m_gbm, flatten = TRUE), c("hp", "wt"))
  expect_identical(
    find_variables(m_lm),
    list(
      response = "mpg",
      conditional = c("cyl", "hp", "wt")
    )
  )
  expect_identical(
    find_variables(m_rf_multi, flatten = TRUE),
    c("Species", "Sepal.Length", "Petal.Length")
  )
})


test_that("get_data, get_response, n_obs", {
  dat <- get_data(m_lm)
  expect_s3_class(dat, "data.frame")
  expect_named(dat, c("mpg", "cyl", "hp", "wt"))
  expect_identical(nrow(dat), 32L)
  # values and factor levels are those of the original data
  expect_s3_class(dat$cyl, "factor")
  expect_identical(levels(dat$cyl), c("4", "6", "8"))
  expect_equal(dat$mpg, d$mpg, tolerance = 1e-8, ignore_attr = TRUE)
  expect_equal(dat$wt, d$wt, tolerance = 1e-8, ignore_attr = TRUE)
  expect_equal(as.character(dat$cyl), as.character(d$cyl), ignore_attr = TRUE)

  dat <- get_data(m_multi)
  expect_s3_class(dat$Species, "factor")
  expect_identical(levels(dat$Species), levels(iris$Species))

  expect_equal(get_response(m_lm), d$mpg, tolerance = 1e-8, ignore_attr = TRUE)
  expect_identical(as.character(get_response(m_bin)), as.character(d$am))

  expect_identical(n_obs(m_lm), 32)
  expect_identical(n_obs(m_multi), 150)
  expect_identical(n_obs(m_gbm), 32)
  expect_identical(n_obs(m_rf), 32)
})


test_that("get_data, get_predicted with factors created from character columns", {
  set.seed(1)
  d2 <- data.frame(
    g = sample(c("a", "b", "c"), 100, replace = TRUE),
    x = rnorm(100),
    stringsAsFactors = FALSE
  )
  d2$y <- 1 + d2$x + c(a = 0, b = 2, c = -1)[d2$g] + rnorm(100, sd = 0.3)
  # as.h2o() creates a string column, which has to be converted to a factor
  hf2 <- h2o::as.h2o(d2)
  hf2$g <- h2o::as.factor(hf2$g)
  m <- h2o::h2o.glm(
    x = c("g", "x"),
    y = "y",
    training_frame = hf2,
    lambda = 0
  )
  dat <- get_data(m)
  expect_s3_class(dat$g, "factor")
  expect_identical(levels(dat$g), c("a", "b", "c"))
  expect_equal(dat$x, d2$x, ignore_attr = TRUE)
  # character columns in new data
  pr <- get_predicted(m, data = d2)
  expect_equal(
    as.vector(pr),
    unname(predict(stats::glm(y ~ g + x, data = d2))),
    tolerance = 1e-5
  )
})


test_that("tweedie and ordinal GLMs", {
  m_tw <- h2o::h2o.glm(
    x = c("wt", "hp"),
    y = "mpg",
    training_frame = hf,
    family = "tweedie",
    tweedie_variance_power = 1.5,
    tweedie_link_power = 0,
    lambda = 0
  )
  expect_identical(model_info(m_tw)$family, "tweedie")
  expect_equal(link_function(m_tw)(2), log(2), tolerance = 1e-8)
  expect_equal(link_inverse(m_tw)(2), exp(2), tolerance = 1e-8)
  expect_identical(find_statistic(m_tw), "t-statistic")

  m_ord <- h2o::h2o.glm(
    x = c("Sepal.Length", "Petal.Length"),
    y = "Species",
    training_frame = hf_iris,
    family = "ordinal",
    lambda = 0
  )
  expect_true(model_info(m_ord)$is_ordinal)
  expect_identical(find_response(m_ord), "Species")
  expect_warning(expect_null(get_parameters(m_ord)), "ordinal")
})


test_that("find_parameters, get_parameters", {
  # names as in H2O
  expect_identical(
    find_parameters(m_lm),
    list(conditional = c("(Intercept)", "cyl.6", "cyl.8", "hp", "wt"))
  )
  expect_identical(
    find_parameters(m_bin, flatten = TRUE),
    c("(Intercept)", "hp", "wt")
  )

  # original (not standardized) scale, as returned by h2o.coef()
  p <- get_parameters(m_lm)
  expect_named(p, c("Parameter", "Estimate"))
  h2o_coef <- h2o::h2o.coef(m_lm)
  expect_equal(p$Estimate, unname(h2o_coef), tolerance = 1e-10)
  expect_false(isTRUE(all.equal(p$Estimate, unname(h2o::h2o.coef_norm(m_lm)))))
  # and equal to glm()
  r_coef <- coef(r_lm)
  expect_equal(
    p$Estimate[match(c("(Intercept)", "cyl.6", "cyl.8", "hp", "wt"), p$Parameter)],
    unname(r_coef[c("(Intercept)", "cyl6", "cyl8", "hp", "wt")]),
    tolerance = 1e-5
  )

  p <- get_parameters(m_bin)
  expect_equal(p$Estimate, unname(h2o::h2o.coef(m_bin)), tolerance = 1e-10)
  expect_equal(
    p$Estimate,
    unname(coef(r_bin)[c("(Intercept)", "hp", "wt")]),
    tolerance = 1e-3
  )

  # multinomial: one set of coefficients per level of the response
  p <- get_parameters(m_multi)
  expect_named(p, c("Parameter", "Estimate", "Response"))
  expect_identical(unique(p$Response), levels(iris$Species))
  expect_identical(
    find_parameters(m_multi),
    list(conditional = c("(Intercept)", "Sepal.Length", "Petal.Length"))
  )
  h2o_coef <- h2o::h2o.coef(m_multi)
  expect_equal(
    p$Estimate[p$Response == "versicolor"],
    h2o_coef$coefs_class_1,
    tolerance = 1e-10
  )

  # no parameters for tree models
  expect_warning(expect_null(get_parameters(m_gbm)), "only available for GLMs")
  expect_warning(expect_null(find_parameters(m_rf)), "only available for GLMs")
  expect_null(suppressWarnings(get_parameters(m_gbm, verbose = FALSE)))
})


test_that("get_statistic", {
  s <- get_statistic(m_lm)
  tab <- as.data.frame(m_lm@model$coefficients_table)
  expect_named(s, c("Parameter", "Statistic"))
  expect_identical(attributes(s)$statistic, "t-statistic")
  expect_equal(s$Statistic, tab$z_value, tolerance = 1e-10)
  # t-values of glm()
  r_t <- summary(r_lm)$coefficients[, "t value"]
  expect_equal(
    s$Statistic[match(c("(Intercept)", "cyl.6", "cyl.8", "hp", "wt"), s$Parameter)],
    unname(r_t[c("(Intercept)", "cyl6", "cyl8", "hp", "wt")]),
    tolerance = 1e-5
  )

  expect_identical(find_statistic(m_lm), "t-statistic")
  expect_identical(find_statistic(m_bin), "z-statistic")
  expect_identical(attributes(get_statistic(m_bin))$statistic, "z-statistic")
  expect_null(find_statistic(m_gbm))

  # no p-values were requested
  expect_warning(expect_null(get_statistic(m_pois)), "compute_p_values")
  expect_warning(expect_null(get_statistic(m_gbm)), "compute_p_values")
})


test_that("link_function, link_inverse", {
  expect_equal(link_function(m_lm)(1.5), 1.5)
  expect_equal(link_inverse(m_lm)(1.5), 1.5)
  expect_equal(link_function(m_bin)(0.3), stats::qlogis(0.3), tolerance = 1e-8)
  expect_equal(link_inverse(m_bin)(0.3), stats::plogis(0.3), tolerance = 1e-8)
  expect_equal(link_function(m_pois)(3), log(3), tolerance = 1e-8)
  expect_equal(link_inverse(m_pois)(1.2), exp(1.2), tolerance = 1e-8)
  expect_equal(link_inverse(m_gbm)(0.3), stats::plogis(0.3), tolerance = 1e-8)
  expect_equal(link_inverse(m_rf)(0.3), 0.3)

  m_gamma <- h2o::h2o.glm(
    x = c("wt", "hp"),
    y = "mpg",
    training_frame = hf,
    family = "gamma",
    lambda = 0,
    seed = 1
  )
  expect_identical(model_info(m_gamma)$link_function, "inverse")
  expect_equal(link_inverse(m_gamma)(2), 0.5, tolerance = 1e-8)
  # inverse link of the linear predictor gives the h2o predictions
  b <- h2o::h2o.coef(m_gamma)
  x_mat <- cbind(1, as.matrix(d[, c("wt", "hp")]))
  eta <- as.vector(x_mat %*% b[c("Intercept", "wt", "hp")])
  expect_equal(
    link_inverse(m_gamma)(eta),
    as.vector(get_predicted(m_gamma)),
    tolerance = 1e-6
  )
})


test_that("get_predicted, gaussian", {
  pr <- get_predicted(m_lm)
  expect_s3_class(pr, "get_predicted")
  expect_length(pr, 32)
  h2o_pr <- as.data.frame(h2o::h2o.predict(m_lm, hf))$predict
  expect_equal(as.vector(pr), h2o_pr, tolerance = 1e-10)
  expect_equal(as.vector(pr), unname(predict(r_lm)), tolerance = 1e-5)

  # new data
  nd <- d[c(1, 5, 10), ]
  pr <- get_predicted(m_lm, data = nd)
  expect_length(pr, 3)
  expect_equal(as.vector(pr), unname(predict(r_lm, newdata = nd)), tolerance = 1e-5)
  expect_equal(
    as.vector(get_predicted(m_lm, data = nd, predict = "link")),
    as.vector(pr),
    tolerance = 1e-10
  )
  # `newdata` is accepted
  expect_identical(as.vector(get_predicted(m_lm, newdata = nd)), as.vector(pr))

  expect_warning(get_predicted(m_lm, ci = 0.95), "standard errors")
  expect_error(get_predicted(m_lm, predict = "prediction"), "Invalid option")
})


test_that("get_predicted, binomial", {
  # probability of the second level of the response
  pr <- get_predicted(m_bin)
  h2o_pr <- as.data.frame(h2o::h2o.predict(m_bin, hf))
  expect_length(pr, 32)
  expect_equal(as.vector(pr), h2o_pr$p1, tolerance = 1e-10)
  expect_equal(as.vector(pr), unname(predict(r_bin, type = "response")), tolerance = 1e-3)
  expect_equal(
    as.vector(get_predicted(m_bin, predict = "link")),
    unname(predict(r_bin, type = "link")),
    tolerance = 1e-3
  )

  nd <- d[1:4, ]
  expect_equal(
    as.vector(get_predicted(m_bin, data = nd)),
    unname(predict(r_bin, newdata = nd, type = "response")),
    tolerance = 1e-3
  )

  # GBM
  pr <- get_predicted(m_gbm)
  expect_equal(
    as.vector(pr),
    as.data.frame(h2o::h2o.predict(m_gbm, hf))$p1,
    tolerance = 1e-10
  )
  expect_true(all(pr > 0 & pr < 1))
  expect_equal(
    as.vector(get_predicted(m_gbm, predict = "link")),
    stats::qlogis(as.vector(pr)),
    tolerance = 1e-10
  )
})


test_that("get_predicted, multinomial", {
  pr <- get_predicted(m_multi)
  h2o_pr <- as.data.frame(h2o::h2o.predict(m_multi, hf_iris))
  # long format with one row per observation and level of the response
  expect_s3_class(pr, "get_predicted")
  expect_named(pr, c("Row", "Response", "Predicted"))
  expect_identical(nrow(pr), 450L)
  expect_identical(unique(pr$Response), levels(iris$Species))
  expect_equal(
    pr$Predicted[pr$Response == "virginica"],
    h2o_pr$virginica,
    tolerance = 1e-10
  )
  # probabilities sum to 1
  expect_equal(
    as.vector(tapply(pr$Predicted, pr$Row, sum)),
    rep(1, 150),
    tolerance = 1e-8,
    ignore_attr = TRUE
  )
  # coefficients reproduce the probabilities (softmax of the linear predictors)
  cf <- get_parameters(m_multi)
  eta <- vapply(
    levels(iris$Species),
    function(lev) {
      b <- cf[cf$Response == lev, ]
      b$Estimate[b$Parameter == "(Intercept)"] +
        b$Estimate[b$Parameter == "Sepal.Length"] * iris$Sepal.Length +
        b$Estimate[b$Parameter == "Petal.Length"] * iris$Petal.Length
    },
    numeric(150)
  )
  prob <- exp(eta) / rowSums(exp(eta))
  expect_equal(
    pr$Predicted[pr$Response == "versicolor"],
    prob[, "versicolor"],
    tolerance = 1e-6,
    ignore_attr = TRUE
  )

  expect_error(get_predicted(m_multi, predict = "link"), "multinomial")
  pr <- get_predicted(m_rf_multi)
  expect_identical(nrow(pr), 450L)
})


test_that("get_predicted, tree models", {
  pr <- get_predicted(m_rf)
  expect_length(pr, 32)
  expect_equal(
    as.vector(pr),
    as.data.frame(h2o::h2o.predict(m_rf, hf))$predict,
    tolerance = 1e-10
  )
  pr <- get_predicted(m_gbm_reg, data = d[1:5, ])
  expect_equal(
    as.vector(pr),
    as.data.frame(h2o::h2o.predict(m_gbm_reg, h2o::as.h2o(d[1:5, ])))$predict,
    tolerance = 1e-10
  )
})
