skip_if_not_installed("fastglm")
skip_if_not_installed("MASS")

# Results for fastglm models are compared with those for equivalent models from
# other packages. fastglm 0.1.5 added fastglm_multinom() and the formula
# interface of fastglm_nb().

data(housing, package = "MASS")
data(quine, package = "MASS")
mt <- mtcars
mt$cyl <- factor(mt$cyl)

model_info_flags <- function(x) {
  info <- model_info(x, verbose = FALSE)
  info[vapply(info, is.logical, logical(1))]
}


# GLMs ---------------------------------------------------------------------

test_that("fastglm() formula fits match glm()", {
  m <- fastglm::fastglm(am ~ wt + cyl, data = mt, family = binomial())
  ref <- glm(am ~ wt + cyl, data = mt, family = binomial())

  expect_true(is_model_supported(m))
  expect_identical(find_statistic(m), "z-statistic")
  expect_equal(get_parameters(m), get_parameters(ref), tolerance = 1e-8)
  # fastglm computes the covariance at the final estimates, glm() at the
  # estimates of the previous iteration
  expect_equal(get_statistic(m), get_statistic(ref), tolerance = 1e-3)
  expect_equal(get_varcov(m), get_varcov(ref), tolerance = 1e-3)
  expect_identical(get_df(m, type = "wald"), Inf)
  expect_equal(get_df(m), get_df(ref))
  expect_equal(find_formula(m), find_formula(ref), ignore_attr = TRUE)
  expect_identical(find_variables(m), find_variables(ref))
  expect_equal(get_data(m), get_data(ref), ignore_attr = TRUE)
  expect_identical(model_info_flags(m), model_info_flags(ref))
  expect_identical(n_obs(m), n_obs(ref))
  expect_equal(get_loglikelihood(m), get_loglikelihood(ref), tolerance = 1e-8)
  expect_equal(
    as.data.frame(get_predicted(m, ci = 0.95)),
    as.data.frame(get_predicted(ref, ci = 0.95)),
    tolerance = 1e-3
  )
})

test_that("fastglm() gaussian fits use t-statistics", {
  m <- fastglm::fastglm(mpg ~ wt + cyl, data = mt)
  ref <- glm(mpg ~ wt + cyl, data = mt)

  expect_identical(find_statistic(m), "t-statistic")
  expect_equal(get_statistic(m), get_statistic(ref), tolerance = 1e-8)
  expect_equal(get_df(m, type = "wald"), get_df(ref, type = "wald"))
  expect_identical(model_info_flags(m), model_info_flags(ref))
})

test_that("glm() with method = fastglm_fit matches glm()", {
  m <- glm(am ~ wt + cyl, data = mt, family = binomial(), method = fastglm::fastglm_fit)
  ref <- glm(am ~ wt + cyl, data = mt, family = binomial())

  expect_s3_class(m, "fastglmFit")
  expect_identical(find_statistic(m), "z-statistic")
  expect_equal(get_parameters(m), get_parameters(ref), tolerance = 1e-8)
  expect_equal(get_statistic(m), get_statistic(ref), tolerance = 1e-3)
})

test_that("fastglm() matrix fits give parameters but no formula", {
  m <- fastglm::fastglm(
    x = stats::model.matrix(~ wt + cyl, data = mt),
    y = mt$am,
    family = binomial()
  )
  ref <- glm(am ~ wt + cyl, data = mt, family = binomial())

  expect_true(is_model_supported(m))
  expect_identical(find_statistic(m), "z-statistic")
  expect_equal(get_parameters(m), get_parameters(ref), tolerance = 1e-8)
  expect_equal(get_statistic(m), get_statistic(ref), tolerance = 1e-3)
  expect_equal(get_varcov(m), get_varcov(ref), tolerance = 1e-3)
  expect_null(find_formula(m, verbose = FALSE))
})

test_that("fastglm() robust covariance matches glm()", {
  skip_if_not_installed("sandwich")
  m <- fastglm::fastglm(am ~ wt + hp, data = mt, family = binomial())
  ref <- glm(am ~ wt + hp, data = mt, family = binomial())

  expect_equal(
    get_varcov(m, vcov = "HC1"),
    get_varcov(ref, vcov = "HC1"),
    tolerance = 1e-4
  )
})

test_that("fastglm_streaming() fits match glm()", {
  idx <- split(seq_len(nrow(mt)), rep(1:2, each = 16))
  src <- fastglm::fastglm_source(
    function(i) mt[idx[[i]], ],
    n_chunks = 2,
    formula = am ~ wt + hp,
    prototype = mt[0, ]
  )
  m <- fastglm::fastglm_streaming(src, family = binomial())
  ref <- glm(am ~ wt + hp, data = mt, family = binomial())

  expect_true(is_model_supported(m))
  expect_identical(find_statistic(m), "z-statistic")
  expect_equal(get_parameters(m), get_parameters(ref), tolerance = 1e-6)
  expect_equal(get_statistic(m), get_statistic(ref), tolerance = 1e-5)
  expect_equal(find_formula(m), find_formula(ref), ignore_attr = TRUE)
})


# Negative binomial models ----------------------------------------------------

test_that("fastglm_nb() formula fits match MASS::glm.nb()", {
  skip_if_not_installed("fastglm", minimum_version = "0.1.5")
  m <- fastglm::fastglm_nb(Days ~ Sex + Age + Eth + Lrn, data = quine)
  ref <- MASS::glm.nb(Days ~ Sex + Age + Eth + Lrn, data = quine)

  expect_identical(find_statistic(m), "z-statistic")
  expect_equal(get_parameters(m), get_parameters(ref), tolerance = 1e-6)
  expect_equal(get_statistic(m), get_statistic(ref), tolerance = 1e-6)
  expect_equal(get_varcov(m), get_varcov(ref), tolerance = 1e-6)
  expect_equal(find_formula(m), find_formula(ref), ignore_attr = TRUE)
  expect_identical(find_variables(m), find_variables(ref))
  expect_equal(get_data(m), get_data(ref), ignore_attr = TRUE)
  expect_identical(model_info_flags(m), model_info_flags(ref))
  expect_identical(get_df(m, type = "wald"), Inf)
  expect_equal(get_loglikelihood(m), get_loglikelihood(ref), tolerance = 1e-8)
  expect_equal(
    as.data.frame(get_predicted(m, ci = 0.95)),
    as.data.frame(get_predicted(ref, ci = 0.95)),
    tolerance = 1e-6
  )
})

test_that("fastglm_nb() matrix fits match MASS::glm.nb()", {
  m <- fastglm::fastglm_nb(
    stats::model.matrix(~ Sex + Age + Eth + Lrn, data = quine),
    quine$Days
  )
  ref <- MASS::glm.nb(Days ~ Sex + Age + Eth + Lrn, data = quine)

  expect_true(is_model_supported(m))
  expect_identical(find_statistic(m), "z-statistic")
  expect_equal(get_parameters(m), get_parameters(ref), tolerance = 1e-6)
  expect_equal(get_statistic(m), get_statistic(ref), tolerance = 1e-6)
  expect_true(model_info(m)$is_negbin)
})


# Count models with a zero component -------------------------------------------

# pscl computes the covariance from a numerical Hessian, which limits the
# agreement of test statistics to about 1e-4

test_that("fastglm_hurdle() fits match pscl::hurdle()", {
  skip_if_not_installed("pscl")
  data(bioChemists, package = "pscl")
  f <- art ~ fem + mar + kid5 + phd + ment | fem + kid5
  m <- fastglm::fastglm_hurdle(f, data = bioChemists)
  ref <- pscl::hurdle(f, data = bioChemists)

  expect_identical(find_statistic(m), "z-statistic")
  expect_identical(find_parameters(m), find_parameters(ref))
  expect_equal(get_parameters(m), get_parameters(ref), tolerance = 1e-5)
  expect_equal(
    get_parameters(m, component = "zi"),
    get_parameters(ref, component = "zi"),
    tolerance = 1e-5
  )
  expect_equal(get_statistic(m), get_statistic(ref), tolerance = 1e-3)
  for (component in c("conditional", "zero_inflated", "all")) {
    expect_equal(
      get_varcov(m, component = component),
      get_varcov(ref, component = component),
      tolerance = 1e-5,
      label = sprintf("get_varcov(component = \"%s\")", component)
    )
  }
  expect_equal(find_formula(m), find_formula(ref), ignore_attr = TRUE)
  expect_identical(find_variables(m), find_variables(ref))
  expect_equal(get_data(m), get_data(ref), ignore_attr = TRUE)
  expect_identical(model_info_flags(m), model_info_flags(ref))
  expect_identical(n_parameters(m), n_parameters(ref))
  expect_identical(n_parameters(m, component = "zi"), n_parameters(ref, component = "zi"))
  expect_identical(get_df(m, type = "wald"), Inf)
  expect_equal(get_loglikelihood(m), get_loglikelihood(ref), tolerance = 1e-8)
  expect_identical(link_inverse(m)(0.3), exp(0.3))

  # the expected response combines both components
  pred <- get_predicted(m, ci = 0.95)
  expect_equal(
    as.vector(pred),
    unname(stats::predict(ref, type = "response")),
    tolerance = 1e-5
  )
  ci <- as.data.frame(pred)
  expect_true(all(ci$CI_low < ci$Predicted & ci$Predicted < ci$CI_high))
  expect_equal(
    as.vector(get_predicted(m, predict = "link")),
    unname(stats::predict(m, type = "link")[, "count"])
  )
})

test_that("fastglm_hurdle() negative binomial fits match pscl::hurdle()", {
  skip_if_not_installed("pscl")
  data(bioChemists, package = "pscl")
  f <- art ~ fem + mar + kid5 + phd + ment
  m <- fastglm::fastglm_hurdle(f, data = bioChemists, dist = "negbin")
  ref <- pscl::hurdle(f, data = bioChemists, dist = "negbin")

  expect_equal(get_parameters(m), get_parameters(ref), tolerance = 1e-5)
  expect_equal(get_statistic(m), get_statistic(ref), tolerance = 1e-3)
  expect_equal(
    get_varcov(m, component = "all"),
    get_varcov(ref, component = "all"),
    tolerance = 1e-5
  )
  expect_identical(model_info_flags(m), model_info_flags(ref))
})

test_that("fastglm_hurdle() robust covariance matches pscl::hurdle()", {
  # fastglm 0.1.5 added sandwich::vcovHC() methods for count models
  skip_if_not_installed("fastglm", minimum_version = "0.1.5")
  skip_if_not_installed("pscl")
  skip_if_not_installed("sandwich")
  data(bioChemists, package = "pscl")
  f <- art ~ fem + mar + kid5 + phd + ment | fem + kid5
  m <- fastglm::fastglm_hurdle(f, data = bioChemists)
  ref <- pscl::hurdle(f, data = bioChemists)

  expect_equal(
    get_varcov(m, component = "all", vcov = "HC0"),
    sandwich::sandwich(ref),
    tolerance = 1e-3
  )
})

test_that("fastglm_zi() fits match pscl::zeroinfl()", {
  skip_if_not_installed("pscl")
  data(bioChemists, package = "pscl")
  f <- art ~ fem + mar + kid5 + phd + ment | fem + kid5
  m <- fastglm::fastglm_zi(f, data = bioChemists)
  ref <- pscl::zeroinfl(f, data = bioChemists)

  expect_identical(find_statistic(m), "z-statistic")
  expect_identical(find_parameters(m), find_parameters(ref))
  # fastglm 0.1.4 stops the EM algorithm of zero-inflated models earlier than
  # 0.1.5, which agrees with pscl to about 1e-6
  expect_equal(get_parameters(m), get_parameters(ref), tolerance = 1e-3)
  expect_equal(get_statistic(m), get_statistic(ref), tolerance = 1e-3)
  expect_equal(
    get_varcov(m, component = "all"),
    get_varcov(ref, component = "all"),
    tolerance = 1e-3
  )
  expect_equal(find_formula(m), find_formula(ref), ignore_attr = TRUE)
  expect_equal(get_data(m), get_data(ref), ignore_attr = TRUE)
  expect_identical(model_info_flags(m), model_info_flags(ref))
  expect_equal(get_loglikelihood(m), get_loglikelihood(ref), tolerance = 1e-7)
  expect_equal(
    as.vector(get_predicted(m)),
    unname(stats::predict(ref, type = "response")),
    tolerance = 1e-3
  )
})

test_that("fastglm_zi() negative binomial fits match pscl::zeroinfl()", {
  skip_if_not_installed("pscl")
  data(bioChemists, package = "pscl")
  f <- art ~ fem + mar + kid5 + phd + ment | ment
  m <- fastglm::fastglm_zi(f, data = bioChemists, dist = "negbin")
  ref <- pscl::zeroinfl(f, data = bioChemists, dist = "negbin")

  expect_equal(get_parameters(m)$Estimate, unname(stats::coef(m)))
  expect_equal(
    get_statistic(m)$Statistic,
    unname(stats::coef(summary(m))[, 3])
  )
  expect_identical(model_info_flags(m), model_info_flags(ref))

  # on this flat likelihood, fastglm 0.1.4 stops the EM algorithm short of the
  # maximum that pscl and fastglm 0.1.5 reach
  skip_if_not_installed("fastglm", minimum_version = "0.1.5")
  expect_equal(get_parameters(m), get_parameters(ref), tolerance = 1e-5)
  expect_equal(get_statistic(m), get_statistic(ref), tolerance = 1e-3)
})

test_that("fastglm_truncated() fits match the count part of pscl::hurdle()", {
  skip_if_not_installed("pscl")
  data(bioChemists, package = "pscl")
  f <- art ~ fem + mar + kid5 + phd + ment
  # the count part of a hurdle model is a zero-truncated model for the
  # positive counts

  for (dist in c("poisson", "negbin")) {
    m <- fastglm::fastglm_truncated(
      f,
      data = subset(bioChemists, art > 0),
      dist = dist
    )
    ref <- pscl::hurdle(f, data = bioChemists, dist = dist)
    label <- sprintf("dist = \"%s\"", dist)

    expect_identical(find_statistic(m), "z-statistic", label = label)
    expect_equal(
      get_parameters(m)$Estimate,
      get_parameters(ref, component = "conditional")$Estimate,
      tolerance = 1e-5,
      label = label
    )
    expect_equal(
      get_statistic(m)$Statistic,
      get_statistic(ref, component = "conditional")$Statistic,
      tolerance = 1e-3,
      label = label
    )
    expect_equal(
      get_varcov(m),
      get_varcov(ref, component = "conditional"),
      tolerance = 1e-5,
      ignore_attr = TRUE,
      label = label
    )
    expect_identical(model_info(m)$is_negbin, dist == "negbin", label = label)
  }

  # the expectation is the mean of the truncated distribution
  m <- fastglm::fastglm_truncated(f, data = subset(bioChemists, art > 0))
  lambda <- exp(stats::predict(m, type = "link"))
  expect_equal(as.vector(get_predicted(m)), unname(lambda / (1 - exp(-lambda))))
  expect_true(model_info(m)$is_count)
  expect_identical(link_inverse(m)(0.3), exp(0.3))
})

test_that("fastglm_twopart() fits match separate glm() fits", {
  set.seed(123)
  d <- data.frame(x1 = rnorm(300), x2 = factor(sample(c("a", "b", "c"), 300, TRUE)))
  positive <- stats::rbinom(300, 1, stats::plogis(0.3 + 0.5 * d$x1)) == 1
  amount <- stats::rgamma(300, shape = 2, rate = 2 / exp(1 + 0.3 * d$x1))
  d$y <- ifelse(positive, amount, 0)

  m <- fastglm::fastglm_twopart(y ~ x1 + x2 | x1, data = d)
  binary_part <- glm(as.integer(y > 0) ~ x1, data = d, family = binomial())
  positive_part <- glm(y ~ x1 + x2, data = d[d$y > 0, ], family = Gamma("log"))

  # the positive part is named "positive_" from fastglm 0.1.5 on, "count_" before
  params <- get_parameters(m)
  expect_identical(unique(params$Component), c("conditional", "zero_inflated"))
  expect_true(all(grepl("^(count|positive)_", find_parameters(m)$conditional)))
  expect_equal(
    params$Estimate[params$Component == "conditional"],
    unname(stats::coef(positive_part)),
    tolerance = 1e-8
  )
  expect_equal(
    params$Estimate[params$Component == "zero_inflated"],
    unname(stats::coef(binary_part)),
    tolerance = 1e-8
  )
  expect_equal(
    get_statistic(m, component = "conditional")$Statistic,
    unname(stats::coef(summary(positive_part))[, 3]),
    tolerance = 1e-6
  )
  expect_equal(
    get_varcov(m, component = "zi"),
    stats::vcov(binary_part),
    tolerance = 1e-6,
    ignore_attr = TRUE
  )

  info <- model_info(m)
  expect_true(info$is_hurdle)
  expect_true(info$is_exponential)
  expect_identical(info$family, "Gamma")
  expect_equal(
    find_formula(m),
    list(conditional = y ~ x1 + x2, zero_inflated = ~x1),
    ignore_attr = TRUE
  )
  expect_identical(find_statistic(m), "z-statistic")

  # the expected response is the probability of a positive response times the
  # mean of the positive part
  expected <- stats::fitted(binary_part) *
    stats::predict(positive_part, newdata = d, type = "response")
  expect_equal(as.vector(get_predicted(m)), unname(expected), tolerance = 1e-6)
})


# Ordinal models ---------------------------------------------------------------

# fastglm takes the covariance of ordinal models from the expected information,
# ordinal::clm() from the observed information. Standard errors and test
# statistics differ by up to about 1 percent.

test_that("fastglm_ordinal() fits match ordinal::clm()", {
  skip_if_not_installed("ordinal")
  m <- fastglm::fastglm_ordinal(Sat ~ Infl + Type + Cont, data = housing, weights = Freq)
  ref <- ordinal::clm(Sat ~ Infl + Type + Cont, data = housing, weights = Freq)

  expect_identical(find_statistic(m), find_statistic(ref))
  params <- get_parameters(m)
  expect_identical(params$Parameter, names(stats::coef(m)))
  expect_equal(params$Estimate, get_parameters(ref)$Estimate, tolerance = 1e-5)
  stat <- get_statistic(m)
  expect_identical(stat$Parameter, params$Parameter)
  expect_equal(stat$Statistic, get_statistic(ref)$Statistic, tolerance = 1e-2)
  expect_equal(get_varcov(m), get_varcov(ref), tolerance = 1e-2, ignore_attr = TRUE)
  expect_identical(colnames(get_varcov(m)), params$Parameter)
  expect_identical(find_parameters(m), list(conditional = params$Parameter))
  expect_equal(find_formula(m), find_formula(ref), ignore_attr = TRUE)
  expect_identical(find_variables(m), find_variables(ref))
  expect_identical(model_info_flags(m), model_info_flags(ref))
  expect_identical(get_df(m, type = "wald"), Inf)
  expect_identical(n_obs(m), stats::nobs(m))
  expect_equal(
    get_loglikelihood(m),
    get_loglikelihood(ref),
    tolerance = 1e-8,
    ignore_attr = TRUE
  )
  expect_identical(link_inverse(m)(0.3), stats::plogis(0.3))

  pred <- as.data.frame(get_predicted(m, ci = 0.95))
  pred_ref <- as.data.frame(get_predicted(ref))
  expect_identical(pred$Response, pred_ref$Response)
  expect_equal(pred$Predicted, pred_ref$Predicted, tolerance = 1e-5)
  expect_true(all(pred$CI_low < pred$Predicted & pred$Predicted < pred$CI_high))
  expect_identical(
    as.character(get_predicted(m, predict = "classification")),
    as.character(stats::predict(m, type = "class"))
  )
})

test_that("fastglm_ordinal() probit fits match ordinal::clm()", {
  skip_if_not_installed("ordinal")
  m <- fastglm::fastglm_ordinal(
    Sat ~ Infl + Type + Cont,
    data = housing,
    weights = Freq,
    link = "probit"
  )
  ref <- ordinal::clm(
    Sat ~ Infl + Type + Cont,
    data = housing,
    weights = Freq,
    link = "probit"
  )

  expect_equal(get_parameters(m)$Estimate, get_parameters(ref)$Estimate, tolerance = 1e-5)
  expect_equal(get_statistic(m)$Statistic, get_statistic(ref)$Statistic, tolerance = 1e-2)
  expect_true(model_info(m)$is_probit)
  expect_identical(link_inverse(m)(0.3), stats::pnorm(0.3))
})

test_that("fastglm_ordinal() partial proportional odds fits match ordinal::clm()", {
  skip_if_not_installed("ordinal")
  m <- fastglm::fastglm_ordinal(
    Sat ~ Infl + Type + Cont,
    data = housing,
    weights = Freq,
    nonparallel = ~Cont
  )
  ref <- ordinal::clm(Sat ~ Infl + Type, nominal = ~Cont, data = housing, weights = Freq)

  expect_s3_class(m, "fastglm_ordinal_partial")
  # clm() puts nominal effects on the thresholds, so their signs are reversed
  thresholds <- c("Low|Medium.(Intercept)", "Medium|High.(Intercept)")
  location <- c("InflMedium", "InflHigh", "TypeApartment", "TypeAtrium", "TypeTerrace")
  nominal <- c("Low|Medium.ContHigh", "Medium|High.ContHigh")
  cf_order <- c(thresholds, location, nominal)
  cf_sign <- rep(c(1, -1), c(7, 2))

  expect_equal(
    get_parameters(m)$Estimate,
    cf_sign * unname(stats::coef(ref)[cf_order]),
    tolerance = 1e-5
  )
  expect_equal(
    get_statistic(m)$Statistic,
    cf_sign * unname(stats::coef(summary(ref))[cf_order, 3]),
    tolerance = 1e-2
  )
  expect_equal(
    sqrt(diag(get_varcov(m))),
    sqrt(diag(stats::vcov(ref)))[cf_order],
    tolerance = 1e-2,
    ignore_attr = TRUE
  )
  expect_identical(model_info_flags(m), model_info_flags(ref))

  pred <- as.data.frame(get_predicted(m))
  pred_ref <- as.data.frame(get_predicted(ref))
  expect_equal(pred$Predicted, pred_ref$Predicted, tolerance = 1e-5)
})

test_that("fastglm_ordinal_streaming() fits match fastglm_ordinal()", {
  hs <- split(seq_len(nrow(housing)), rep(1:3, each = 24))
  src <- fastglm::fastglm_source(
    function(i) housing[hs[[i]], ],
    n_chunks = 3,
    formula = Sat ~ Infl + Type + Cont,
    weights = "Freq",
    prototype = housing[0, ]
  )
  m <- fastglm::fastglm_ordinal_streaming(src)
  ref <- fastglm::fastglm_ordinal(
    Sat ~ Infl + Type + Cont,
    data = housing,
    weights = Freq
  )

  expect_true(is_model_supported(m))
  expect_identical(find_statistic(m), "z-statistic")
  expect_equal(get_parameters(m), get_parameters(ref), tolerance = 1e-6)
  expect_equal(get_statistic(m), get_statistic(ref), tolerance = 1e-5)
  expect_identical(model_info_flags(m), model_info_flags(ref))
})


# Multinomial models -------------------------------------------------------------

test_that("fastglm_multinom() fits match nnet::multinom()", {
  skip_if_not_installed("fastglm", minimum_version = "0.1.5")
  skip_if_not_installed("nnet")
  m <- fastglm::fastglm_multinom(Type ~ Infl + Cont, data = housing, weights = Freq)
  ref <- nnet::multinom(Type ~ Infl + Cont, data = housing, weights = Freq, trace = FALSE)

  expect_identical(find_statistic(m), "z-statistic")
  expect_identical(find_parameters(m), find_parameters(ref))

  # nnet orders coefficients by response level, fastglm by parameter
  params <- get_parameters(m)
  expect_named(params, colnames(get_parameters(ref)))
  merged <- merge(params, get_parameters(ref), by = c("Parameter", "Response"))
  expect_identical(nrow(merged), nrow(params))
  expect_equal(merged$Estimate.x, merged$Estimate.y, tolerance = 1e-4)

  stat <- get_statistic(m)
  expect_identical(stat[c("Parameter", "Response")], params[c("Parameter", "Response")])
  merged <- merge(stat, get_statistic(ref), by = c("Parameter", "Response"))
  expect_equal(merged$Statistic.x, merged$Statistic.y, tolerance = 1e-4)

  vc <- get_varcov(m)
  expect_identical(colnames(vc), paste0(params$Response, ":", params$Parameter))
  expect_equal(vc, get_varcov(ref)[colnames(vc), colnames(vc)], tolerance = 1e-4)

  expect_equal(find_formula(m), find_formula(ref), ignore_attr = TRUE)
  expect_identical(find_variables(m), find_variables(ref))
  expect_identical(model_info_flags(m), model_info_flags(ref))
  expect_identical(n_parameters(m), n_parameters(ref))
  expect_identical(get_df(m, type = "wald"), Inf)
  # nnet counts rows rather than the sum of the weights as observations
  expect_equal(
    get_loglikelihood(m),
    get_loglikelihood(ref),
    tolerance = 1e-6,
    ignore_attr = TRUE
  )
  expect_identical(link_inverse(m)(0.3), stats::plogis(0.3))

  newdata <- housing[c(1, 4, 7), ]
  pred <- as.data.frame(get_predicted(m, data = newdata, ci = 0.95))
  pred_ref <- as.data.frame(get_predicted(ref, data = newdata))
  merged <- merge(pred, pred_ref, by = c("Row", "Response"))
  expect_identical(nrow(merged), 12L)
  expect_equal(merged$Predicted.x, merged$Predicted.y, tolerance = 1e-4)
  expect_true(all(pred$CI_low < pred$Predicted & pred$Predicted < pred$CI_high))
})
