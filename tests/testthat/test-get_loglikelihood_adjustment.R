test_that("get_loglikelihood_adjustment handles identity and expm1 transforms", {
  m_id <- lm(wt ~ mpg, data = mtcars)
  expect_equal(get_loglikelihood_adjustment(m_id), 0)

  # negative response values should also return 0 for identity
  d_neg <- data.frame(y = -mtcars$wt, x = mtcars$mpg)
  m_neg <- lm(y ~ x, data = d_neg)
  expect_equal(get_loglikelihood_adjustment(m_neg), 0)

  # d/dy expm1(y) = exp(y) = d/dy exp(y), so adjusted logLik must match exp(y)
  m_exp <- lm(exp(wt) ~ mpg, data = mtcars)
  m_expm1 <- lm(expm1(wt) ~ mpg, data = mtcars)
  expect_equal(
    get_loglikelihood_adjustment(m_expm1),
    get_loglikelihood_adjustment(m_exp),
    tolerance = 1e-6
  )
  expect_equal(
    as.numeric(get_loglikelihood(m_expm1, check_response = TRUE)),
    as.numeric(get_loglikelihood(m_exp, check_response = TRUE)),
    tolerance = 1e-6
  )

  # weighted expm1
  set.seed(123)
  d_w <- mtcars
  d_w$w <- abs(rnorm(nrow(d_w), mean = 1))
  m_exp_w <- lm(exp(wt) ~ mpg, weights = w, data = d_w)
  m_expm1_w <- lm(expm1(wt) ~ mpg, weights = w, data = d_w)
  expect_equal(
    get_loglikelihood_adjustment(m_expm1_w),
    get_loglikelihood_adjustment(m_exp_w),
    tolerance = 1e-6
  )
})

test_that("get_loglikelihood_adjustment uses Jacobian fallback without weights", {
  # log(y + 1) must match log1p(y)
  m_log1p <- lm(log1p(wt) ~ mpg, data = mtcars)
  m_log_plus1 <- lm(log(wt + 1) ~ mpg, data = mtcars)
  expect_equal(
    get_loglikelihood_adjustment(m_log_plus1),
    get_loglikelihood_adjustment(m_log1p),
    tolerance = 1e-6
  )
  expect_equal(
    as.numeric(get_loglikelihood(m_log_plus1, check_response = TRUE)),
    as.numeric(get_loglikelihood(m_log1p, check_response = TRUE)),
    tolerance = 1e-6
  )

  # log(y, base = 2) must match log2(y)
  m_log2 <- lm(log2(wt) ~ mpg, data = mtcars)
  m_log_base2 <- lm(log(wt, base = 2) ~ mpg, data = mtcars)
  expect_equal(
    get_loglikelihood_adjustment(m_log_base2),
    get_loglikelihood_adjustment(m_log2),
    tolerance = 1e-6
  )

  # log(log(y)) matches analytic Jacobian sum(log(1 / (y * log(y))))
  m_loglog <- lm(log(log(mpg)) ~ wt, data = mtcars)
  expected_loglog <- sum(log(1 / (mtcars$mpg * log(mtcars$mpg))))
  expect_equal(
    get_loglikelihood_adjustment(m_loglog),
    expected_loglog,
    tolerance = 1e-5
  )

  # log(y + c) and log(c - y) match the analytic Jacobian
  m_log_plus2 <- lm(log(wt + 2) ~ mpg, data = mtcars)
  expect_equal(
    get_loglikelihood_adjustment(m_log_plus2),
    sum(log(1 / (mtcars$wt + 2))),
    tolerance = 1e-6
  )
  m_sqrt_plus2 <- lm(sqrt(wt + 2) ~ mpg, data = mtcars)
  expect_equal(
    get_loglikelihood_adjustment(m_sqrt_plus2),
    sum(log(0.5 / sqrt(mtcars$wt + 2))),
    tolerance = 1e-6
  )
  m_log_i <- lm(I(log(wt + 2)) ~ mpg, data = mtcars)
  expect_equal(
    get_loglikelihood_adjustment(m_log_i),
    sum(log(1 / (mtcars$wt + 2))),
    tolerance = 1e-6
  )

  # unsupported transformations return NULL and warn instead of adding dlnorm()
  m_inverse <- lm(1 / wt ~ mpg, data = mtcars)
  expect_null(get_loglikelihood_adjustment(m_inverse))
  expect_warning(
    get_loglikelihood(m_inverse, check_response = TRUE),
    regex = "Could not compute"
  )
})

test_that("get_loglikelihood_adjustment, log(c - y) uses the Jacobian of the reflected log", {
  m <- lm(log(40 - mpg) ~ hp + wt, data = mtcars)
  y <- mtcars$mpg
  # d log(40 - y) / dy = -1 / (40 - y), so |J| = 1 / (40 - y)
  expect_equal(get_loglikelihood_adjustment(m), sum(log(1 / (40 - y))), tolerance = 1e-6)
  # log-likelihood of y by hand: normal density of log(40 - y) times |J|
  sigma_ml <- sqrt(sum(residuals(m)^2) / nobs(m))
  by_hand <- sum(stats::dnorm(log(40 - y), mean = fitted(m), sd = sigma_ml, log = TRUE) - log(40 - y))
  expect_equal(
    as.numeric(get_loglikelihood(m, check_response = TRUE)),
    by_hand,
    tolerance = 1e-6
  )
})
