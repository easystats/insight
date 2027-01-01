skip_on_cran()
skip_if_not_installed("lme4")
skip_if_not_installed("performance")

set.seed(123)
d_units <- data.frame(g = factor(rep(1:30, each = 20)), x = rnorm(600))
eta <- 0.5 * d_units$x + rep(rnorm(30, sd = 0.6), each = 20)
d_units$t <- eta + 0.5 * stats::rt(600, 6)
d_units$t100 <- 100 * d_units$t
d_units$p <- c(rep(0, 10), rep(1, 10), stats::plogis(eta[-(1:20)] + rnorm(580, sd = 0.3)))

# proportion of the random effects variance, does not depend on the unit
var_ratio <- function(model, ...) {
  out <- get_variance(model, verbose = FALSE, ...)
  out$var.random / (out$var.random + out$var.residual)
}

test_that("get_variance, Student's t models", {
  skip_if_not_installed("glmmTMB", minimum_version = "1.1.10")
  m1 <- glmmTMB::glmmTMB(t ~ x + (1 | g), d_units, family = glmmTMB::t_family())
  m2 <- glmmTMB::glmmTMB(t100 ~ x + (1 | g), d_units, family = glmmTMB::t_family())
  dof <- unname(glmmTMB::family_params(m1))
  expect_equal(
    get_variance_residual(m1),
    stats::sigma(m1)^2 * dof / (dof - 2),
    tolerance = 1e-6,
    ignore_attr = TRUE
  )
  expect_equal(var_ratio(m1), var_ratio(m2), tolerance = 1e-3)
  # both models estimate the variance of the same residuals
  m3 <- lme4::lmer(t ~ x + (1 | g), d_units)
  expect_equal(var_ratio(m1), var_ratio(m3), tolerance = 0.05)
})

test_that("get_variance, variance of Student's t distribution for brms models", {
  # only the draws of the parameter are needed, so we do not fit a model
  model <- function(nu, formula = list()) {
    structure(list(nu = nu, formula = formula), class = c("mock_nu", "brmsfit"))
  }
  registerS3method("as.matrix", "mock_nu", function(x, ...) as.matrix(x$nu))
  registerS3method("formula", "mock_nu", function(x, ...) x$formula)
  expect_equal(.variance_family_student(model(c(3, 5)), 2), 8, tolerance = 1e-6)
  # fixed degrees of freedom
  fixed <- model(NULL, list(pfix = list(nu = 6)))
  expect_equal(.variance_family_student(fixed, 2), 6, tolerance = 1e-6)
  # variance is not finite
  expect_warning(
    {
      out <- .variance_family_student(model(2), 2)
    },
    regex = "degrees of freedom"
  )
  expect_identical(out, NA_real_)
})

test_that("get_variance, trigamma approximation agrees with the delta method", {
  skip_if_not_installed("glmmTMB", minimum_version = "1.1.10")
  # the same code computes the variance of Tweedie models, which are slow to fit
  m <- glmmTMB::glmmTMB(p ~ x + (1 | g), d_units, family = glmmTMB::ordbeta())
  expect_equal(
    get_variance_residual(m, approximation = "trigamma"),
    get_variance_residual(m, approximation = "delta"),
    tolerance = 0.15,
    ignore_attr = TRUE
  )
})
