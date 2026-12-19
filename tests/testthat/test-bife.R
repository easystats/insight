skip_on_cran()
skip_if_not_installed("bife")

d <- iris
d$long <- as.numeric(d$Sepal.Length > 5)
m <- bife::bife(long ~ Sepal.Width + Petal.Length + Petal.Width | Species, data = d, model = "logit")
ape <- bife::get_APEs(m)

test_that("model_info, bife", {
  expect_true(model_info(m)$is_binomial)
  expect_true(model_info(m)$is_logit)
})

test_that("model_info, bifeAPEs", {
  # average partial effects are on the response scale, so they are linear
  expect_false(is.null(model_info(ape)))
  expect_true(model_info(ape)$is_linear)
  expect_false(model_info(ape)$is_logit)
})

test_that("get_statistic, bifeAPEs", {
  out <- get_statistic(ape)
  s <- summary(ape)
  expect_identical(out$Parameter, names(ape$delta))
  expect_equal(out$Statistic, unname(s[, 3]), tolerance = 1e-4)
  expect_identical(find_statistic(ape), "z-statistic")
})

test_that("model_info, summary.bifeAPEs", {
  s <- summary(ape)
  expect_true(model_info(s)$is_linear)
  expect_identical(model_info(s)$family, model_info(ape)$family)
  expect_identical(find_parameters(s)$conditional, rownames(s))
})
