test_that("in-sample linear predictions retain excluded positions and row names", {
  data <- data.frame(
    x = c(1, 2, NA, 4, 5, 6, 7, 8),
    y = c(2, NA, 8, 4, 8, 7, 9, 11),
    row.names = letters[1:8]
  )
  model <- lm(y ~ x, data = data, na.action = na.exclude)
  predictions <- get_predicted(model, ci = 0.95)
  expected <- predict(model, interval = "confidence")
  out <- as.data.frame(predictions)
  expect_equal(out$Predicted, unname(expected[, "fit"]))
  expect_equal(out$CI_low, unname(expected[, "lwr"]))
  expect_equal(out$CI_high, unname(expected[, "upr"]))
  expect_identical(rownames(attr(predictions, "ci_data")), rownames(data))
  expect_identical(rownames(attr(predictions, "data")), rownames(data))

  boot <- get_predicted(model, iterations = 5)
  expect_identical(rownames(attr(boot, "iterations")), rownames(data))
  expect_true(all(is.na(as.data.frame(boot)[2:3, ])))

  expect_identical(which(is.na(as.vector(get_predicted(model, data = data)))), 3L)
  expect_identical(which(is.na(as.vector(get_predicted(model, newdata = data)))), 3L)
  omitted <- lm(y ~ x, data = data, na.action = na.omit)
  expect_length(get_predicted(omitted), sum(complete.cases(data)))
})

test_that("binomial predictions and classifications retain excluded positions", {
  data <- data.frame(
    x = c(1, 2, NA, 4, 5, 6, 7, 8),
    y = factor(c("no", NA, "yes", "no", "yes", "no", "yes", "no"))
  )
  model <- glm(y ~ x, data = data, family = binomial, na.action = na.exclude)
  expect_equal(as.vector(get_predicted(model)), unname(predict(model, type = "response")))
  classification <- as.vector(get_predicted(model, predict = "classification"))
  expect_length(classification, nrow(data))
  expect_identical(which(is.na(classification)), c(2L, 3L))
})
