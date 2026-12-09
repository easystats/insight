skip_on_cran()
skip_if_not_installed("nnet")

test_that("multinomial links transform each observation's class probabilities", {
  fit <- nnet::multinom(
    Species ~ Sepal.Length + Sepal.Width,
    data = iris,
    trace = FALSE,
    decay = 0.1
  )
  newdata <- iris[c(1, 51, 101), ]
  probabilities <- predict(fit, newdata, type = "probs")
  design <- model.matrix(~ Sepal.Length + Sepal.Width, data = newdata)
  logits <- cbind(0, tcrossprod(design, coef(fit)))
  dimnames(logits) <- dimnames(probabilities)
  inverse <- link_inverse(fit)
  link <- link_function(fit)

  expect_equal(inverse(logits), probabilities, tolerance = 1e-10)
  expect_equal(
    inverse(logits[1, , drop = FALSE]),
    probabilities[1, , drop = FALSE],
    tolerance = 1e-10
  )
  expect_equal(inverse(logits + c(1000, -1000, 500)), probabilities, tolerance = 1e-10)
  expect_equal(link(probabilities), logits - rowMeans(logits), tolerance = 1e-10)
  expect_identical(dimnames(link(probabilities)), dimnames(probabilities))
  expect_identical(dimnames(inverse(logits)), dimnames(logits))
  expect_equal(inverse(link(probabilities)), probabilities, tolerance = 1e-10)
  extreme <- matrix(c(.Machine$integer.max, 0L, -.Machine$integer.max), nrow = 1)
  expect_identical(inverse(extreme), matrix(c(1, 0, 0), nrow = 1))
  expect_error(inverse(logits[1, ]), "one row per observation")
  expect_error(inverse(logits[1, ]), "without matrix dimensions")
  expect_error(link(probabilities[, -1]), "matrix with 2 columns")

  long <- get_predicted(fit, data = newdata)
  expect_identical(long$Predicted, as.vector(probabilities))
})


test_that("multinomial links retain zero probabilities and missing rows", {
  fit <- nnet::multinom(Species ~ Sepal.Length, data = iris, trace = FALSE, decay = 0.1)
  probabilities <- rbind(
    first = c(0, 0.2, 0.8),
    second = c(1, 0, 0),
    missing = rep(NA_real_, 3)
  )
  colnames(probabilities) <- levels(iris$Species)
  inverse <- link_inverse(fit)
  link <- link_function(fit)

  logits <- link(probabilities)
  expect_identical(logits["first", 1], -Inf)
  expect_equal(sum(logits["first", -1]), 0, tolerance = 1e-12)
  expect_equal(inverse(logits), probabilities, tolerance = 1e-12)
  expect_identical(
    inverse(matrix(c(0, NaN, 1), nrow = 1)),
    matrix(NaN, nrow = 1, ncol = 3)
  )
  expect_error(link(matrix(0, 1, 3)), "positive")
  expect_error(inverse(matrix(-Inf, 1, 3)), "finite")
})


test_that("multinomial links distinguish binary factors and count matrices", {
  binary <- droplevels(subset(iris, Species != "virginica"))
  fit <- nnet::multinom(Species ~ Sepal.Length, data = binary, trace = FALSE)
  probabilities <- c(0.2, 0.5, 0.8)
  expect_identical(link_function(fit)(probabilities), stats::qlogis(probabilities))
  expect_equal(
    link_inverse(fit)(stats::qlogis(probabilities)),
    probabilities,
    tolerance = 1e-12
  )

  counts <- data.frame(a = c(2, 4, 6, 9), b = c(8, 6, 4, 1), x = 1:4)
  fit <- nnet::multinom(cbind(a, b) ~ x, data = counts, trace = FALSE)
  probabilities <- predict(fit, type = "probs")
  expect_equal(link_inverse(fit)(log(probabilities)), probabilities, tolerance = 1e-12)
  expect_equal(
    link_inverse(fit)(link_function(fit)(probabilities)),
    probabilities,
    tolerance = 1e-12
  )
})
