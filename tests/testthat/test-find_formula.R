test_that("`find_formula` works with `mgcv::gam()`", {
  skip_if_not_installed("mgcv")
  set.seed(2) ## simulate some data...
  dat <- mgcv::gamSim(1, n = 50, dist = "normal", scale = 2, verbose = FALSE)
  b <- mgcv::gam(
    list(y ~ s(x0) + s(x1) + s(x2), ~ s(x3)),
    family = mgcv::gaulss(),
    data = dat
  )

  f <- find_formula(b)
  expect_named(f, c("conditional", "scale"))
  expect_identical(f$conditional, formula("y ~ s(x0) + s(x1) + s(x2)"))
  expect_identical(f$scale, formula("~s(x3)"))
})


test_that("formula warns for badly formulated response", {
  data(iris)
  model <- lm(iris[, 2] ~ Species, data = iris)
  expect_warning(formula_ok(model), regex = "Using indexed")
})

test_that("formula warns when using backticks", {
  data(mtcars)
  colnames(mtcars)[1] <- "1_mpg"
  m <- lm(`1_mpg` ~ gear, data = mtcars)
  expect_warning(expect_false(formula_ok(m)), regex = "syntactically")
  expect_silent(expect_true(formula_ok(m, checks = "dollar")))
  expect_error(formula_ok(m, checks = c("dollar", "test")), regex = "invalid options")
  # null model checks formula
  expect_warning(null_model(m), regex = "Looks like")
  expect_silent(null_model(m, verbose = FALSE))
  # message types
  expect_message(expect_false(formula_ok(m, action = "message")), regex = "syntactically")
  expect_error(expect_false(formula_ok(m, action = "error")), regex = "syntactically")
  # add own message
  expect_message(
    expect_false(
      formula_ok(m, action = "message", prefix_msg = "Test-Unit failed.")
    ),
    regex = "Test-Unit failed"
  )
})

test_that("find_formula() warns for each pattern that formula_ok() checks", {
  data(mtcars)
  expect_warning(
    find_formula(lm(mtcars$mpg ~ mtcars$wt)),
    regex = "Using `$`",
    fixed = TRUE
  )
  expect_warning(
    find_formula(lm(mpg ~ poly(wt, 2, raw = T), data = mtcars)), # nolint
    regex = "raw = T"
  )
  expect_warning(
    find_formula(lm(mtcars[, 1] ~ wt, data = mtcars)),
    regex = "Using indexed"
  )
  expect_warning(
    find_formula(lm(
      mpg ~ `a b`,
      data = data.frame(mpg = 1:5, `a b` = 5:1, check.names = FALSE)
    )),
    regex = "syntactically"
  )

  # patterns in formulas with more than one part
  f <- list(conditional = y ~ x, random = ~ 1 | `my group`)
  expect_silent(formula_ok(f))
  f <- list(conditional = y ~ `x 1`, random = ~ 1 | g)
  expect_warning(formula_ok(f), regex = "syntactically")

  # no warnings
  expect_silent(find_formula(lm(mpg ~ poly(wt, 2, raw = TRUE), data = mtcars)))
  expect_silent(find_formula(lm(mtcars[, 1] ~ wt, data = mtcars), verbose = FALSE))
})
