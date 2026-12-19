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

test_that("model_info, get_statistic and find_statistic, summary.bifeAPEs", {
  s <- summary(ape)
  expect_true(model_info(s)$is_linear)
  expect_true(is_model(s))
  expect_true(is_model_supported(s))
  out <- get_statistic(s)
  expect_identical(out$Parameter, rownames(s))
  expect_equal(out$Statistic, unname(s[, 3]), tolerance = 1e-8)
  expect_identical(find_statistic(s), "z-statistic")
  expect_identical(find_parameters(s, flatten = TRUE), rownames(s))
  expect_identical(get_parameters(s)$Parameter, rownames(s))
  expect_equal(get_parameters(s)$Estimate, unname(s[, 1]), tolerance = 1e-8)
  expect_silent(find_parameters(s))
})
