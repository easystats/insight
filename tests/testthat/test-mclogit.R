skip_on_cran()
skip_if_not_installed("mclogit")

data(Transport, package = "mclogit")
mod_mb <- mclogit::mblogit(factor(gear) ~ mpg + hp, data = mtcars, trace = FALSE)
mod_mc <- mclogit::mclogit(
  resp | suburb ~ distance + cost,
  data = Transport,
  trace = FALSE
)

test_that("mblogit and mclogit is not linear", {
  skip_if_not(packageVersion("mclogit") >= "0.9.1")
  expect_false(model_info(mod_mb)$is_linear)
  expect_true(model_info(mod_mb)$is_logit)
  expect_true(is_model(mod_mb))
  expect_true(is_model_supported(mod_mb))

  expect_false(model_info(mod_mc)$is_linear)
  expect_true(model_info(mod_mc)$is_logit)
  expect_true(is_model(mod_mc))
  expect_true(is_model_supported(mod_mc))
})

test_that("get_parameters", {
  out <- get_parameters(mod_mb)
  expect_equal(
    out$Estimate,
    c(-5.76561, -30.95279, 0.5077, 1.05108, -0.03696, 0.0582),
    tolerance = 1e-4
  )
  expect_identical(
    out$Parameter,
    gsub("(.*)~(.*)", "\\2", names(coef(mod_mb)))
  )
  expect_identical(
    out$Response,
    c("4", "5", "4", "5", "4", "5")
  )
  out <- get_parameters(mod_mc)
  expect_equal(out$Estimate, c(-1.4394, -0.97753), tolerance = 1e-4)
  expect_identical(colnames(out), c("Parameter", "Estimate"))
})

test_that("get_statistic", {
  out <- get_statistic(mod_mb)
  expect_equal(
    out$Statistic,
    c(-0.52735, -2.51803, 1.30274, 2.44884, -1.04056, 2.16406),
    tolerance = 1e-4
  )
  expect_identical(
    out$Parameter,
    gsub("(.*)~(.*)", "\\2", names(coef(mod_mb)))
  )
  expect_identical(
    out$Response,
    c("4", "5", "4", "5", "4", "5")
  )
  out <- get_statistic(mod_mc)
  expect_equal(out$Statistic, c(-27.06905, -24.51836), tolerance = 1e-4)
  expect_identical(colnames(out), c("Parameter", "Statistic"))
})

test_that("find_predictors", {
  expect_identical(
    find_predictors(mod_mb),
    list(conditional = c("mpg", "hp"))
  )
  expect_identical(
    find_predictors(mod_mc),
    list(conditional = c("distance", "cost"))
  )
})

test_that("find_formula", {
  expect_equal(
    find_formula(mod_mb),
    list(conditional = factor(gear) ~ mpg + hp),
    ignore_attr = TRUE
  )
  expect_equal(
    find_formula(mod_mc),
    list(conditional = cbind(resp, suburb) ~ distance + cost),
    ignore_attr = TRUE
  )
})

test_that("find_response", {
  expect_identical(find_response(mod_mb), "gear")
  expect_identical(find_response(mod_mc), "cbind(resp, suburb)")
  expect_identical(find_response(mod_mc, combine = FALSE), c("resp", "suburb"))
})

test_that("find_statistic", {
  expect_identical(find_statistic(mod_mb), "z-statistic")
  expect_identical(find_statistic(mod_mc), "z-statistic")
})


test_that("find_formula, random effects in parentheses", {
  skip_on_cran()
  set.seed(667)
  d <- data.frame(g = factor(rep(1:15, each = 20)), x = rnorm(300))
  d$y <- factor(sample(c("a", "b", "c"), 300, replace = TRUE))
  m1 <- suppressWarnings(mclogit::mblogit(
    y ~ x,
    data = d,
    random = ~ 1 | g,
    trace = FALSE
  ))
  m2 <- suppressWarnings(mclogit::mblogit(
    y ~ x,
    data = d,
    random = (~ 1 | g),
    trace = FALSE
  ))
  f1 <- find_formula(m1)
  f2 <- find_formula(m2)
  expect_equal(f2$random, f1$random, ignore_attr = TRUE)
  expect_equal(f2$conditional, f1$conditional, ignore_attr = TRUE)
  expect_identical(find_predictors(m2, effects = "all", flatten = TRUE), c("x", "g"))
  expect_identical(find_random(m2, flatten = TRUE), "g")
})


test_that("get_predicted, mblogit", {
  nd <- data.frame(mpg = c(15, 25), hp = c(150, 100))

  # probabilities of all response categories, with SE and CI on the logit scale
  pr <- predict(mod_mb, newdata = nd, type = "response", se.fit = TRUE)
  out <- as.data.frame(get_predicted(mod_mb, data = nd, ci = 0.95))
  out <- out[order(out$Response, out$Row), ]
  expect_identical(out$Response, rep(c("3", "4", "5"), each = 2))
  expect_equal(out$Predicted, as.vector(pr$fit), tolerance = 1e-8, ignore_attr = TRUE)
  expect_equal(as.vector(tapply(out$Predicted, out$Row, sum)), c(1, 1), tolerance = 1e-8)
  expect_equal(out$SE, as.vector(pr$se.fit), tolerance = 1e-8, ignore_attr = TRUE)
  se_logit <- as.vector(pr$se.fit / (pr$fit * (1 - pr$fit)))
  expect_equal(
    out$CI_low,
    plogis(qlogis(as.vector(pr$fit)) - qnorm(0.975) * se_logit),
    tolerance = 1e-8,
    ignore_attr = TRUE
  )
  expect_equal(
    out$CI_high,
    plogis(qlogis(as.vector(pr$fit)) + qnorm(0.975) * se_logit),
    tolerance = 1e-8,
    ignore_attr = TRUE
  )
  expect_true(all(out$CI_low > 0 & out$CI_high < 1))

  # log-odds against the reference category
  pr <- predict(mod_mb, newdata = nd, type = "link", se.fit = TRUE)
  out <- as.data.frame(get_predicted(mod_mb, data = nd, predict = "link", ci = 0.95))
  out <- out[order(out$Response, out$Row), ]
  expect_identical(out$Response, rep(c("4", "5"), each = 2))
  expect_equal(out$Predicted, as.vector(pr$fit), tolerance = 1e-8, ignore_attr = TRUE)
  expect_equal(
    out$CI_high,
    as.vector(pr$fit + qnorm(0.975) * pr$se.fit),
    tolerance = 1e-8,
    ignore_attr = TRUE
  )

  # predicted response category
  out <- get_predicted(mod_mb, data = nd, predict = "classification")
  expect_identical(as.character(out), c("3", "4"))

  # without data, predictions for the model data
  out <- get_predicted(mod_mb)
  expect_identical(nrow(out), 96L)
})
