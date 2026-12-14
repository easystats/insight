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
  expect_silent(fun1 <- get_transformation(m1))
  expect_equal(c(fun1$transformation(5), fun1$inverse(5)), c(log(5.5), exp(5) - 0.5))
  expect_equal(get_transformation(m2, verbose = FALSE)$inverse(5), exp(5) - 0.5)
  fun3 <- get_transformation(m3)
  expect_equal(c(fun3$transformation(5), fun3$inverse(5)), c(sqrt(7), 25 - 2))
  expect_equal(get_transformation("log(y + 0.5)")$inverse(1), exp(1) - 0.5)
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
  expect_equal(get_transformation(m1)$inverse(predicted), exp(predicted) + 2)
  predicted <- predict(m2)[1:3]
  expect_equal(get_transformation(m2)$inverse(predicted), exp(predicted) - 2)
  predicted <- predict(m3)[1:3]
  expect_equal(get_transformation(m3)$inverse(predicted), predicted^2 + 3)
  expect_equal(get_transformation(m4)$transformation(6), sqrt(9))
  # not a shifted response, so no transformation is returned
  m5 <- lm(log(40 - mpg) ~ hp, data = mtcars)
  expect_null(find_transformation(m5))
  expect_identical(find_transformation(lm(log(mpg) ~ hp, data = mtcars)), "log")
})
