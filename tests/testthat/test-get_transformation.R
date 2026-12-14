test_that("get_transformation - detect powers", {
  data(iris)
  m <- lm(Sepal.Length^2 ~ Species, data = iris)
  fun <- get_transformation(m)
  expect_identical(fun$transformation(2), 4)
  expect_identical(fun$inverse(4), 2)
  m <- lm(I(Sepal.Length^3) ~ Species, data = iris)
  fun <- get_transformation(m)
  expect_identical(fun$transformation(2), 8)
  expect_identical(fun$inverse(8), 2)
  m <- lm(Sepal.Length^4.7 ~ Species, data = iris)
  fun <- get_transformation(m)
  expect_equal(fun$transformation(2), 25.99208, tolerance = 1e-3)
  expect_equal(fun$inverse(25.99208), 2, tolerance = 1e-3)

  # fail for power to 0
  data(mtcars)
  mod <- lm(mpg^0 ~ hp, data = mtcars)
  expect_message(
    {
      out <- get_transformation(mod)
    },
    regex = "The transformation"
  )
  expect_null(out)
})


test_that("get_transformation - detect scale", {
  data(mtcars)
  m <- lm(mpg / 0.7 ~ hp, data = mtcars)
  fun <- get_transformation(m)
  expect_equal(fun$transformation(2), 2 / 0.7, tolerance = 1e-3)
  expect_equal(fun$inverse(2 / 0.7), 2, tolerance = 1e-3)
  m <- lm(I(mpg / 0.7) ~ hp, data = mtcars)
  fun <- get_transformation(m)
  expect_equal(fun$transformation(2), 2 / 0.7, tolerance = 1e-3)
  expect_equal(fun$inverse(2 / 0.7), 2, tolerance = 1e-3)
})


test_that("get_transformation - box-cox", {
  data(mtcars)
  m <- lm((mpg^0.7 - 1) / 0.7 ~ hp, data = mtcars)
  fun <- get_transformation(m)
  expect_equal(fun$transformation(2), (2^0.7 - 1) / 0.7, tolerance = 1e-3)
  expect_equal(fun$inverse((2^0.7 - 1) / 0.7), 2, tolerance = 1e-3)
  m <- lm(I((mpg^0.7 - 1) / 0.7) ~ hp, data = mtcars)
  fun <- get_transformation(m)
  expect_equal(fun$transformation(2), (2^0.7 - 1) / 0.7, tolerance = 1e-3)
  expect_equal(fun$inverse((2^0.7 - 1) / 0.7), 2, tolerance = 1e-3)
})


test_that("get_transformation - include_all", {
  model <- lm(mpg ~ log(wt) + I(gear^2) + exp(am), data = mtcars)
  out <- get_transformation(model, include_all = TRUE)
  expect_named(out, c("response", "conditional"))
  expect_named(out$conditional, c("wt", "gear", "am"))
  expect_equal(out$conditional$gear$transformation(2), 4, tolerance = 1e-3)
  expect_equal(out$conditional$gear$inverse(2), sqrt(2), tolerance = 1e-3)
})


test_that("get_transformation - base-log", {
  mdl <- lm(log(dist, base = 8) ~ speed, data = cars)
  f <- get_transformation(mdl)
  expect_equal(f$transformation(10), 1.10730936496245, tolerance = 1e-5)
  expect_equal(f$inverse(1.10730936496245), 10, tolerance = 1e-4)
  mdl <- lm(log(dist, base = 10) ~ speed, data = cars)
  f <- get_transformation(mdl)
  expect_equal(f$transformation(10), 1, tolerance = 1e-4)
  expect_equal(f$inverse(1), 10, tolerance = 1e-4)
})

test_that("get_transformation - simple transformations", {
  cases <- list(
    log2 = lm(log2(mpg) ~ hp, data = mtcars),
    log10 = lm(log10(mpg) ~ hp, data = mtcars),
    log1p = lm(log1p(mpg) ~ hp, data = mtcars),
    exp = lm(exp(mpg / 100) ~ hp, data = mtcars),
    sqrt = lm(sqrt(mpg) ~ hp, data = mtcars),
    expm1 = lm(expm1(mpg / 100) ~ hp, data = mtcars)
  )
  expected <- list(
    log2 = c(log2(5), 2^5),
    log10 = c(log10(5), 10^5),
    log1p = c(log1p(5), expm1(5)),
    exp = c(exp(5), log(5)),
    sqrt = c(sqrt(5), 5^2),
    expm1 = c(expm1(5), log1p(5))
  )
  for (nm in names(cases)) {
    fun <- get_transformation(cases[[nm]])
    expect_equal(c(fun$transformation(5), fun$inverse(5)), expected[[nm]], info = nm)
  }
})

test_that("get_transformation handles log(y + c) and sqrt(y + c)", {
  m1 <- lm(log(mpg + 0.5) ~ hp, data = mtcars)
  m2 <- lm(log(0.5 + mpg) ~ hp, data = mtcars)
  m3 <- lm(sqrt(mpg + 2) ~ hp, data = mtcars)
  fun1 <- get_transformation(m1)
  expect_silent(get_transformation(m1))
  expect_equal(c(fun1$transformation(5), fun1$inverse(5)), c(log(5.5), exp(5) - 0.5), tolerance = 1e-8)
  expect_equal(get_transformation(m2, verbose = FALSE)$inverse(5), exp(5) - 0.5, tolerance = 1e-8)
  fun3 <- get_transformation(m3)
  expect_equal(c(fun3$transformation(5), fun3$inverse(5)), c(sqrt(7), 25 - 2), tolerance = 1e-8)
  expect_equal(get_transformation("log(y + 0.5)")$inverse(1), exp(1) - 0.5, tolerance = 1e-8)
})

test_that("get_transformation handles negative constants and constants written first", {
  m1 <- lm(log(mpg - 2) ~ hp, data = mtcars)
  m2 <- lm(log(2 + mpg) ~ hp, data = mtcars)
  m3 <- lm(sqrt(mpg - 3) ~ hp, data = mtcars)
  m4 <- lm(sqrt(3 + mpg) ~ hp, data = mtcars)
  expect_identical(find_transformation(m1), "log(x+-2)")
  expect_identical(find_transformation(m2), "log(x+2)")
  expect_identical(find_transformation(m3), "sqrt(x+-3)")
  expect_identical(find_transformation(m4), "sqrt(x+3)")
  predicted <- predict(m1)[1:3]
  expect_equal(get_transformation(m1)$inverse(predicted), exp(predicted) + 2, tolerance = 1e-8)
  predicted <- predict(m2)[1:3]
  expect_equal(get_transformation(m2)$inverse(predicted), exp(predicted) - 2, tolerance = 1e-8)
  predicted <- predict(m3)[1:3]
  expect_equal(get_transformation(m3)$inverse(predicted), predicted^2 + 3, tolerance = 1e-8)
  expect_equal(get_transformation(m4)$transformation(6), sqrt(9), tolerance = 1e-8)
  expect_identical(find_transformation(lm(log(mpg) ~ hp, data = mtcars)), "log")
})

test_that("get_transformation handles log(c - y)", {
  m <- lm(log(40 - mpg) ~ hp, data = mtcars)
  expect_identical(find_transformation(m), "log(40-x)")
  fun <- get_transformation(m)
  expect_equal(fun$transformation(30), log(10), tolerance = 1e-8)
  predicted <- predict(m)[1:3]
  expect_equal(fun$inverse(predicted), 40 - exp(predicted), tolerance = 1e-8)
  expect_equal(fun$inverse(fun$transformation(c(12, 25))), c(12, 25), tolerance = 1e-8)
  # sqrt(c - y) is not supported
  expect_null(find_transformation(lm(sqrt(40 - mpg) ~ hp, data = mtcars)))
})

test_that("find_transformation keeps constants for all spellings", {
  expected <- c(
    "log(y + 1)" = "log(x+1)",
    "log(1 + y)" = "log(x+1)",
    "I(log(y + 1))" = "log(x+1)",
    "I(log(y + 2))" = "log(x+2)",
    "(log(y + 2))" = "log(x+2)",
    "I(sqrt(y + 3))" = "sqrt(x+3)",
    "log((y + 1))" = "log(x+1)",
    "log((y + 1) + 2)" = "log(x+3)",
    "log(y + 1 + 1)" = "log(x+2)",
    "log(y + 0.1410131 + 0.01)" = "log(x+0.1510131)",
    "log(y + 2 - 1)" = "log(x+1)",
    "log(y + pi)" = "log(x+3.14159265358979)",
    "log(d$y + 1)" = "log(x+1)",
    "log(1 + d$y)" = "log(x+1)",
    "log(d[[\"y\"]] + 1)" = "log(x+1)",
    "sqrt(d$y + 3)" = "sqrt(x+3)",
    "log(y, base = 10)" = "log(x,base=10)",
    "log(y, 10)" = "log(x,base=10)",
    "log(y, base = 1e-1)" = "log(x,base=0.1)",
    "log(`my-var`, base = 10)" = "log(x,base=10)",
    "log(2 - y)" = "log(2-x)",
    "log(40 - y + 2)" = "log(42-x)",
    "sqrt(y + 3)" = "sqrt(x+3)",
    "sqrt(3 + y)" = "sqrt(x+3)",
    "sqrt(y - 3)" = "sqrt(x+-3)",
    "sqrt(y)" = "sqrt"
  )
  for (i in seq_along(expected)) {
    expect_identical(
      find_transformation(names(expected)[i]),
      unname(expected[i]),
      info = names(expected)[i]
    )
  }
  expect_null(find_transformation("sqrt(40 - y)"))
  # inverse functions include the constant
  expect_equal(get_transformation("I(log(y + 2))")$inverse(1), exp(1) - 2, tolerance = 1e-8)
  expect_equal(get_transformation("log((y + 1))")$inverse(1), exp(1) - 1, tolerance = 1e-8)
  expect_equal(get_transformation("log(d$y + 1)")$inverse(1), exp(1) - 1, tolerance = 1e-8)
  expect_equal(
    get_transformation("log(y + 0.1410131 + 0.01)")$inverse(1),
    exp(1) - 0.1510131,
    tolerance = 1e-8
  )
  expect_equal(get_transformation("log(y + pi)")$inverse(1), exp(1) - pi, tolerance = 1e-8)
  expect_equal(get_transformation("I(sqrt(y + 3))")$inverse(2), 4 - 3, tolerance = 1e-8)
  # constants made of calls are still constants
  expect_identical(find_transformation("log(y + sqrt(4))"), "log(x+2)")
})

test_that("find_transformation, known limitations of the constant detection", {
  expect_identical(find_transformation("log(y + x)"), "log")
})

test_that("shifted logarithms with an explicit base have no known inverse", {
  terms <- c(
    "log(y - 1, base = 2)",
    "log(y + 1, base = 10)",
    "log(y + 1, 10)",
    "log(base = 10, x = (y + 1))",
    "I(log(y + 1, base = 10))"
  )
  for (term in terms) {
    expect_null(find_transformation(term), info = term)
    expect_null(get_transformation(term), info = term)
  }
  model <- lm(log(mpg - 1, base = 2) ~ hp, data = mtcars)
  expect_null(get_transformation(model))
  expect_null(get_loglikelihood_adjustment(model))
  expect_warning(
    get_loglikelihood(model, check_response = TRUE),
    regex = "Could not compute corrected"
  )
  ll <- get_loglikelihood(model, check_response = TRUE, verbose = FALSE)
  expect_no_warning(get_loglikelihood(model, check_response = TRUE, verbose = FALSE))
  expect_equal(as.numeric(ll), as.numeric(stats::logLik(model)), tolerance = 1e-8)
})

test_that("shift constants use supported finite scalar arithmetic", {
  terms <- c(
    "log(y + NA_real_)",
    "log(y + NaN)",
    "log(y + Inf)",
    "sqrt(y + (-Inf))",
    "log(y + 1:2)",
    "sqrt(y + c(1, 2))",
    "log(y + 1e308 + 1e308)",
    "log(y + cos(0))"
  )
  for (term in terms) {
    expect_null(find_transformation(term), info = term)
    expect_null(get_transformation(term), info = term)
  }
  expect_identical(find_transformation("log(y + 1 / 2)"), "log(x+0.5)")
  expect_identical(find_transformation("log(y + exp(1))"), paste0("log(x+", exp(1), ")"))
})

test_that("a simple shift does not hide a later unsupported term", {
  expect_null(find_transformation(c("log(y + 1)", "log(sqrt(y) + 1)")))
  expect_null(find_transformation(c("sqrt(y + 1)", "sqrt(abs(y) + 1)")))
})

test_that("find_transformation returns NULL for shifted nested calls", {
  nested <- c(
    "log(scale(y) + 3)", "log(sqrt(y) + 1)", "log(abs(y) + 1)", "log(exp(y) + 1)",
    "log(log(y) + 1)", "log(I(y) + 1)", "log(sqrt(y) - 1)", "log(2 - sqrt(y))",
    "log(scale(y) - 3)", "log(1 + sqrt(y))", "log(y / 2 + 1)", "log(y^2 + 1)",
    "log(-y + 3)", "log(scale(d$y) + 3)", "sqrt(abs(y) + 1)", "sqrt(scale(y) + 3)",
    "sqrt(log(y) + 1)", "sqrt(y / 2 + 1)"
  )
  for (i in nested) {
    expect_null(find_transformation(i), info = i)
    expect_null(get_transformation(i), info = i)
  }
  # find_terms() splits this response at the "+"
  expect_null(find_transformation(lm(log(1 + sqrt(mpg)) ~ hp, data = mtcars)))
})

test_that("find_transformation, accessors in the response", {
  d <- mtcars
  m1 <- lm(log(d$mpg + 1) ~ hp, data = d)
  m2 <- lm(log(d[["mpg"]] + 1) ~ hp, data = d)
  m3 <- lm(sqrt(d$mpg + 3) ~ hp, data = d)
  expect_identical(find_transformation(m1), "log(x+1)")
  expect_identical(find_transformation(m2), "log(x+1)")
  expect_identical(find_transformation(m3), "sqrt(x+3)")
  predicted <- predict(m1)[1:3]
  expect_equal(get_transformation(m1)$inverse(predicted), exp(predicted) - 1, tolerance = 1e-8)
})

test_that("get_loglikelihood warns for unknown shifted transformations", {
  m <- lm(log(abs(mpg) + 1) ~ hp, data = mtcars)
  expect_null(find_transformation(m))
  expect_null(get_loglikelihood_adjustment(m))
  expect_warning(
    get_loglikelihood(m, check_response = TRUE),
    regex = "Could not compute corrected"
  )
  ll <- get_loglikelihood(m, check_response = TRUE, verbose = FALSE)
  expect_no_warning(get_loglikelihood(m, check_response = TRUE, verbose = FALSE))
  expect_equal(as.numeric(ll), as.numeric(stats::logLik(m)), tolerance = 1e-8)
  m2 <- lm(log(scale(mpg) + 3) ~ hp, data = mtcars)
  expect_warning(
    get_loglikelihood(m2, check_response = TRUE),
    regex = "Could not compute corrected"
  )
})

test_that("get_loglikelihood does not warn for unsupported responses without a shifted log", {
  # unknown transformation without a shifted log() or sqrt()
  m <- lm(scale(mpg) ~ hp, data = mtcars)
  expect_no_warning(get_loglikelihood(m, check_response = TRUE))
  # time series model without formula
  m_arima <- arima(lh, order = c(1, 0, 0))
  expect_no_warning(get_loglikelihood(m_arima, check_response = TRUE))
  # binomial models with a comparison or a proportion as response
  skip_if_not_installed("lme4")
  data(sleepstudy, package = "lme4")
  m_glmer <- suppressMessages(lme4::glmer(
    I(Reaction > 250) ~ Days + (1 | Subject),
    data = sleepstudy,
    family = binomial()
  ))
  expect_no_warning(get_loglikelihood(m_glmer, check_response = TRUE))
  data(cbpp, package = "lme4")
  cbpp$prop <- cbpp$incidence / cbpp$size
  m_prop <- suppressMessages(lme4::glmer(
    prop ~ period + (1 | herd),
    data = cbpp,
    weights = size,
    family = binomial()
  ))
  expect_no_warning(get_loglikelihood(m_prop, check_response = TRUE))
  m_cbind <- suppressMessages(lme4::glmer(
    cbind(incidence, size - incidence) ~ period + (1 | herd),
    data = cbpp,
    family = binomial()
  ))
  expect_no_warning(get_loglikelihood(m_cbind, check_response = TRUE))
})
