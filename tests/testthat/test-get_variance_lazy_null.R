skip_if_not_installed("lme4")
skip_if_not_installed("performance")

# counts the calls of null_model() while evaluating `expr`
count_null_fits <- function(expr) {
  n <- 0L
  orig <- insight::null_model
  testthat::local_mocked_bindings(
    null_model = function(...) {
      n <<- n + 1L
      orig(...)
    },
    .package = "insight"
  )
  force(expr)
  n
}

# values with an explicitly supplied null model, which is what get_variance()
# used before the null model was fitted lazily
expect_same_variances <- function(m, ...) {
  expected <- get_variance(m, null_model = null_model(m), verbose = FALSE, ...)
  observed <- get_variance(m, verbose = FALSE, ...)
  expect_identical(names(observed), names(expected))
  expect_equal(observed, expected, tolerance = 1e-10, ignore_attr = TRUE)
}

test_that("get_variance() fits no null model for Gaussian, binomial and Gamma models", {
  data(sleepstudy, package = "lme4")
  data(cbpp, package = "lme4")
  m_gauss <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = sleepstudy)
  m_binom <- lme4::glmer(
    cbind(incidence, size - incidence) ~ period + (1 | herd),
    data = cbpp,
    family = binomial()
  )
  m_gamma <- lme4::glmer(
    Reaction ~ Days + (1 | Subject),
    data = sleepstudy,
    family = Gamma("log")
  )
  for (m in list(m_gauss, m_binom, m_gamma)) {
    expect_identical(count_null_fits(get_variance(m, verbose = FALSE)), 0L)
    expect_same_variances(m)
  }
  expect_identical(count_null_fits(get_variance_residual(m_binom, verbose = FALSE)), 0L)
  expect_identical(count_null_fits(get_variance_random(m_gamma, verbose = FALSE)), 0L)
})

test_that("get_variance() still fits the null model where the family needs it", {
  data(cbpp, package = "lme4")
  set.seed(123)
  d <- data.frame(g = gl(20, 10), x = rnorm(200))
  d$y <- rpois(200, exp(0.5 + 0.2 * d$x + rnorm(20, sd = 0.4)[d$g]))
  m_pois <- lme4::glmer(y ~ x + (1 | g), data = d, family = poisson())
  expect_identical(count_null_fits(get_variance(m_pois, verbose = FALSE)), 1L)
  expect_same_variances(m_pois)

  m_binom <- lme4::glmer(
    cbind(incidence, size - incidence) ~ period + (1 | herd),
    data = cbpp,
    family = binomial()
  )
  expect_identical(
    count_null_fits(get_variance(m_binom, approximation = "observation_level", verbose = FALSE)),
    1L
  )
  expect_same_variances(m_binom, approximation = "observation_level")

  # components that do not need the null model do not fit it
  expect_identical(count_null_fits(get_variance_fixed(m_pois, verbose = FALSE)), 0L)
  expect_identical(count_null_fits(get_variance_random(m_pois, verbose = FALSE)), 0L)
})

test_that("a null model passed to get_variance() is used", {
  data(sleepstudy, package = "lme4")
  m <- lme4::glmer(Reaction ~ Days + (1 | Subject), data = sleepstudy, family = Gamma("log"))
  expect_identical(
    count_null_fits(get_variance(m, null_model = null_model(m), verbose = FALSE)),
    1L
  )
})
