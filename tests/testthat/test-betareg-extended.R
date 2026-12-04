skip_on_cran()

test_that("extended beta regression uses response means and full covariance", {
  skip_if_not_installed("betareg", "3.2-4")
  skip_if_not_installed("numDeriv")
  data("LossAversion", package = "betareg", envir = environment())
  fit <- betareg::betareg(
    invest ~ grade * (arrangement + age) + male | arrangement + male + grade,
    data = LossAversion
  )
  grid <- get_datagrid(fit, by = "grade")
  expected <- unname(predict(fit, newdata = grid, type = "response"))

  expect_identical(fit$dist, "xbetax")
  result <- expect_no_warning(as.data.frame(get_predicted(fit, data = grid, ci = 0.9)))
  expect_identical(result$Predicted, expected)
  expect_length(result$SE, nrow(grid))
  expect_true(all(is.finite(result$SE) & result$SE > 0))
  expect_equal(result$CI_low, expected - qnorm(0.95) * result$SE, tolerance = 1e-12)
  expect_equal(result$CI_high, expected + qnorm(0.95) * result$SE, tolerance = 1e-12)

  # Vary only the fitted log exceedance parameter to isolate its contribution.
  covariance <- vcov(fit, model = "full")
  covariance[] <- 0
  covariance["Log(nu)", "Log(nu)"] <- 1
  shifted_mean <- function(step) {
    shifted <- fit
    shifted$nu <- fit$nu * exp(step)
    unname(predict(shifted, newdata = grid, type = "response"))
  }
  step <- 1e-4
  expected_se <- abs(shifted_mean(step) - shifted_mean(-step)) / (2 * step)
  result <- as.data.frame(get_predicted(fit, data = grid, vcov = covariance))
  expect_equal(result$SE, expected_se, tolerance = 1e-6)

  prediction <- get_predicted(
    fit,
    predict = NULL,
    type = "response",
    newdata = grid,
    ci = NULL
  )
  expect_identical(as.numeric(prediction), expected)
  expect_null(attr(prediction, "ci_data"))
  expect_identical(
    as.numeric(suppressWarnings(get_predicted(fit, data = grid, predict = "link"))),
    unname(predict(fit, newdata = grid, type = "link"))
  )
})
