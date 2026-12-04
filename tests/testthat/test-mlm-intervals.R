test_that("multivariate lm intervals match the separate response fits", {
  model <- lm(cbind(mpg, hp, drat) ~ factor(cyl) + wt, data = mtcars)
  data <- mtcars[c(4, 1, 3), , drop = FALSE]
  predictions <- stats::predict(model, newdata = data)
  intervals <- get_predicted_ci(model, predictions, data = data, ci = c(0.8, 0.95))
  output <- as.data.frame(get_predicted(model, data = data, ci = 0.95))

  expect_identical(intervals$Row, rep(seq_len(nrow(data)), times = ncol(predictions)))
  expect_identical(intervals$Response, rep(colnames(predictions), each = nrow(data)))

  for (response in colnames(predictions)) {
    reference <- lm(stats::reformulate(c("factor(cyl)", "wt"), response), data = mtcars)
    expected <- stats::predict(
      reference,
      newdata = data,
      se.fit = TRUE,
      interval = "confidence"
    )
    expected_80 <- stats::predict(
      reference,
      newdata = data,
      interval = "confidence",
      level = 0.8
    )
    actual <- intervals[intervals$Response == response, , drop = FALSE]
    actual_output <- output[output$Response == response, , drop = FALSE]

    expect_equal(actual$SE, unname(expected$se.fit), tolerance = 1e-12)
    expect_equal(actual$CI_low_0.95, unname(expected$fit[, "lwr"]), tolerance = 1e-12)
    expect_equal(actual$CI_high_0.95, unname(expected$fit[, "upr"]), tolerance = 1e-12)
    expect_equal(actual$CI_low_0.8, unname(expected_80[, "lwr"]), tolerance = 1e-12)
    expect_equal(actual$CI_high_0.8, unname(expected_80[, "upr"]), tolerance = 1e-12)
    expect_equal(
      actual_output$Predicted,
      unname(predictions[, response]),
      tolerance = 1e-12
    )
    expect_equal(actual_output$CI_low, actual$CI_low_0.95, tolerance = 1e-12)
    expect_equal(actual_output$CI_high, actual$CI_high_0.95, tolerance = 1e-12)
  }
})

test_that("multivariate lm intervals follow the supplied row and response keys", {
  model <- lm(cbind(mpg, hp) ~ cyl + wt, data = mtcars)
  predictions <- as.data.frame(get_predicted(model, verbose = FALSE))
  all_intervals <- get_predicted_ci(model, stats::predict(model))
  rows <- c(57, 1, 2)

  expected <- all_intervals[rows, ]
  expect_equal(get_predicted_ci(model, predictions[rows, ]), expected, tolerance = 1e-12)
})

test_that("multivariate lm intervals use the rows and weights of the joint fit", {
  data <- mtcars
  data$hp[2] <- NA_real_
  data$weights <- seq_len(nrow(data))
  model <- lm(
    cbind(mpg, hp) ~ cyl + wt,
    data = data,
    weights = weights,
    na.action = na.exclude
  )
  reference <- lm(mpg ~ cyl + wt, data = data, weights = weights, subset = !is.na(hp))

  estimates <- get_predicted_ci(model, stats::predict(model))
  expected <- stats::predict(reference, se.fit = TRUE, interval = "confidence")
  actual <- estimates[estimates$Response == "mpg", , drop = FALSE]
  expect_identical(actual$Row, seq_len(nobs(model)))
  expect_equal(actual$SE, unname(expected$se.fit), tolerance = 1e-12)
  expect_equal(actual$CI_low, unname(expected$fit[, "lwr"]), tolerance = 1e-12)
  expect_equal(actual$CI_high, unname(expected$fit[, "upr"]), tolerance = 1e-12)
})

test_that("multivariate confidence intervals retain their columns for empty data", {
  model <- lm(cbind(mpg, hp) ~ cyl + wt, data = mtcars)
  result <- get_predicted_ci(model, data = mtcars[0, , drop = FALSE], ci = c(0.8, 0.95))
  expect_named(
    result,
    c("Row", "Response", "SE", "CI_low_0.8", "CI_high_0.8", "CI_low_0.95", "CI_high_0.95")
  )
  expect_shape(result, nrow = 0L)
})
