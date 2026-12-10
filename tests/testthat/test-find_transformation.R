test_that("find_transformation - identity", {
  model <- lm(Sepal.Length ~ Species, data = iris)
  expect_identical(find_transformation(model), "identity")
})

test_that("find_transformation - log", {
  model <- lm(log(Sepal.Length) ~ Species, data = iris)
  expect_identical(find_transformation(model), "log")
  expect_identical(find_transformation("log(Sepal.Length)"), "log")
})

test_that("find_transformation - log for function names", {
  # "time" is a function name - make sure this works correctly
  iris$time <- iris$Sepal.Length
  model <- lm(log(time) ~ Species, data = iris)
  expect_identical(find_transformation(model), "log")
  expect_identical(find_transformation("log(time)"), "log")
})

test_that("find_transformation - log+x", {
  model <- lm(log(Sepal.Length + 3) ~ Species, data = iris)
  expect_identical(find_transformation(model), "log(x+3)")
})

test_that("find_transformation - log, base", {
  mdl <- lm(log(dist, base = 10) ~ speed, data = cars)
  expect_identical(find_transformation(mdl), "log(x,base=10)")
})

test_that("find_transformation - log+x 2", {
  model <- lm(log(2 + Sepal.Length) ~ Species, data = iris)
  expect_identical(find_transformation(model), "log(x+2)")
  expect_identical(find_transformation("log(2 + Sepal.Length)"), "log(x+2)")
})

test_that("find_transformation - log-log", {
  model <- lm(log(log(Sepal.Length)) ~ Species, data = iris)
  expect_identical(find_transformation(model), "log-log")
})

test_that("find_transformation - sqrt", {
  model <- lm(sqrt(Sepal.Length) ~ Species, data = iris)
  expect_identical(find_transformation(model), "sqrt")
})

test_that("find_transformation - power-1", {
  model <- lm(I(Sepal.Length^2) ~ Species, data = iris)
  expect_identical(find_transformation(model), "power")
})

test_that("find_transformation - power-2", {
  model <- lm(I(Sepal.Length^2.5) ~ Species, data = iris)
  expect_identical(find_transformation(model), "power")
})

test_that("find_transformation - scale", {
  model <- lm(mpg / 0.7 ~ hp, data = mtcars)
  expect_identical(find_transformation(model), "scale")
  model <- lm(I(mpg / 0.7) ~ hp, data = mtcars)
  expect_identical(find_transformation(model), "scale")
})

test_that("find_transformation - box-cox", {
  m <- lm((mpg^0.7 - 1) / 0.7 ~ hp, data = mtcars)
  expect_identical(find_transformation(m), "box-cox")
  m <- lm(I((mpg^0.7 - 1) / 0.7) ~ hp, data = mtcars)
  expect_identical(find_transformation(m), "box-cox")
})

test_that("find_transformation - box-cox, minus", {
  m <- lm((mpg^-1.3 - 1) / -1.3 ~ hp, data = mtcars)
  expect_identical(find_transformation(m), "box-cox")
  expect_identical(
    get_transformation(m)$transformation(5),
    0.67430248265846,
    tolerance = 1e-4
  )
  expect_identical(
    get_transformation(m)$inverse(0.67430248265846),
    5,
    tolerance = 1e-4
  )
})

test_that("find_transformation - unknown", {
  model <- lm(I(2 * mpg + 3) ~ hp, data = mtcars)
  expect_null(find_transformation(model))
})

test_that("unsupported response transformations do not give an identity inverse", {
  center_response <- function(x) x - mean(x)
  models <- list(
    custom = lm(center_response(mpg) ~ hp, data = mtcars),
    composed = lm(center_response(log(mpg)) ~ hp, data = mtcars),
    scaled = lm(scale(mpg) ~ hp, data = mtcars),
    qualified = lm(base::scale(mpg) ~ hp, data = mtcars),
    shifted = lm(mpg + 3 ~ hp, data = mtcars),
    repeated = lm(mpg + mpg ~ hp, data = mtcars),
    negated = lm(-mpg ~ hp, data = mtcars)
  )

  for (case in names(models)) {
    model <- models[[case]]
    expect_null(find_transformation(model), label = paste("find for", case))
    expect_null(get_transformation(model), label = paste("get for", case))
    expect_identical(
      unname(find_transformation(model, include_all = TRUE)$response),
      NA_character_,
      label = paste("find all for", case)
    )
    expect_identical(
      unname(get_transformation(model, include_all = TRUE)$response),
      list(NULL),
      label = paste("get all for", case)
    )
  }

  model <- glm(cbind(am, 1 - am) ~ hp, data = mtcars, family = binomial())
  expect_identical(find_transformation(model), "identity")
  expect_identical(find_transformation("cbind(x - y)"), "identity")
  expect_identical(find_transformation("survival::Surv(time, status)"), "identity")
})

test_that("a computed response function reports an unknown transformation", {
  term <- "(function(x) x)(mpg)"
  expect_null(find_transformation(term))
  expect_null(get_transformation(term))
})

test_that("nested model formulas preserve arithmetic in each response", {
  local_mocked_bindings(find_formula = function(x, ...) x$formula)
  nested_formula <- structure(
    list(shifted = list(conditional = mpg + 3 ~ hp), logged = list(conditional = log(disp) ~ hp)),
    class = c("insight_formula", "list"),
    is_mv = "1"
  )
  model <- structure(list(formula = nested_formula), class = "stanmvreg")

  terms <- .find_transformation_terms(model)
  expect_identical(terms$shifted$response, "mpg + 3")
  expect_identical(terms$logged$response, "log(disp)")
  expect_identical(find_transformation(model), c(logged = "log"))
})

test_that("finding all transformations preserves unknown terms", {
  center_term <- function(x) x - mean(x)
  model <- lm(I(2 * mpg + 3) ~ log(hp) + center_term(wt), data = mtcars)

  expect_identical(
    find_transformation(model, include_all = TRUE),
    list(
      response = c(mpg = NA_character_),
      conditional = c(hp = "log", `center_term(wt)` = NA_character_)
    )
  )
})

test_that("find_transformation - strange bayestestR example", {
  mod <- lm(log(mpg) ~ gear + hp, data = mtcars)
  expect_identical(find_transformation(mod), "log")
})

test_that("find_transformation - inverse", {
  data(iris)
  model <- lm(1 / Sepal.Length ~ Species, data = iris)
  expect_identical(find_transformation(model), "inverse")
  expect_identical(find_transformation("1 / Sepal.Length"), "inverse")
})

test_that("find_transformation - detect powers", {
  # styler: off
  data(iris)
  m1 <- lm(Sepal.Length^(1 / 2) ~ Species, data = iris)
  m2 <- lm(Sepal.Length^2 ~ Species, data = iris)
  m3 <- lm(I(Sepal.Length^(1 / 2)) ~ Species, data = iris)
  m4 <- lm(I(Sepal.Length^3) ~ Species, data = iris)
  m5 <- lm(I(Sepal.Length^2) ~ Species, data = iris)
  m6 <- lm(Sepal.Length^2.3 ~ Species, data = iris)
  m7 <- lm(Sepal.Length^-0.5 ~ Species, data = iris)

  expect_identical(insight::find_transformation(m1), "power")
  expect_identical(insight::find_transformation(m2), "power")
  expect_identical(insight::find_transformation(m3), "power")
  expect_identical(insight::find_transformation(m4), "power")
  expect_identical(insight::find_transformation(m5), "power")
  expect_identical(insight::find_transformation(m6), "power")
  expect_identical(insight::find_transformation(m7), "power")
  expect_identical(insight::find_transformation("Sepal.Length^-0.5"), "power")

  # power **

  m1 <- lm(Sepal.Length**(1 / 2) ~ Species, data = iris)
  m2 <- lm(Sepal.Length**2 ~ Species, data = iris)
  m3 <- lm(I(Sepal.Length**(1 / 2)) ~ Species, data = iris)
  m4 <- lm(I(Sepal.Length**3) ~ Species, data = iris)
  m5 <- lm(I(Sepal.Length**2) ~ Species, data = iris)
  m6 <- lm(I(Sepal.Length**1.8) ~ Species, data = iris)

  expect_identical(insight::find_transformation(m1), "power")
  expect_identical(insight::find_transformation(m2), "power")
  expect_identical(insight::find_transformation(m3), "power")
  expect_identical(insight::find_transformation(m4), "power")
  expect_identical(insight::find_transformation(m5), "power")
  expect_identical(insight::find_transformation(m6), "power")
  # styler: on
})


test_that("find_transformation - detect powers", {
  skip_if_not_installed("lme4")
  data(mtcars)
  model <- lme4::lmer(mpg ~ log(wt) + I(gear^2) + exp(am) + vs + (1 | cyl), data = mtcars)
  expect_identical(find_transformation(model), "identity")
  expect_identical(
    find_transformation(model, include_all = TRUE),
    list(
      response = c(mpg = "identity"),
      conditional = c(wt = "log", gear = "power", am = "exp", vs = "identity"),
      random = c(cyl = "identity")
    )
  )
})


test_that("find_transformation - works with log-edge cases", {
  set.seed(1)
  n <- 30
  x <- rlnorm(n = n, meanlog = 3, sdlog = 1)
  y <- exp(2 + log(x) + rnorm(n, sd = 3))
  d <- data.frame(x, y)
  m <- lm(log(y) ~ log(x), data = d)

  expect_identical(find_transformation(m), "log")
  expect_identical(
    find_transformation(m, include_all = TRUE),
    list(response = c(y = "log"), conditional = c(x = "log"))
  )
})

test_that("find_transformation() works for Formula objects", {
  skip_if_not_installed("Formula")
  f <- Formula::Formula(y ~ x)
  expect_identical(length(f), c(1L, 1L))
  out <- insight:::.restore_transformation_response(
    list(response = "y", conditional = "x"),
    list(conditional = f)
  )
  expect_identical(out$response, "y")
  f2 <- Formula::Formula(log(y) + z ~ x)
  out <- insight:::.restore_transformation_response(
    list(response = c("y", "z"), conditional = "x"),
    list(conditional = f2)
  )
  expect_identical(out$response, "log(y) + z")
})
