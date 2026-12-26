skip_on_cran()
skip_if_not_installed("curl")
skip_if_offline()
skip_on_os("mac")
skip_if_not_installed("brms")
skip_if_not_installed("httr2")
skip_if_not_installed("performance")

# Issue #1307

test_that("get_variance, var.fixed includes mo(), the population-level predictor", {
  m <- suppressWarnings(download_model("brms_mo1"))
  skip_if(is.null(m))
  out <- .compute_variance_fixed(m, mixed_effects_info = NULL)
  linpred <- brms::posterior_linpred(m, re_formula = NA)
  expect_equal(out, stats::var(colMeans(linpred)), tolerance = 1e-8)
  # brms' own model matrix has no column for mo(), only the intercept
  expect_identical(colnames(brms::standata(m)$X), "Intercept")
  expect_gt(out, 1)
})

test_that("get_variance, var.fixed equals the variance of X %*% beta for linear terms", {
  m <- suppressWarnings(download_model("brms_mixed_9"))
  skip_if(is.null(m))
  expected <- stats::var(as.vector(brms::standata(m)$X %*% brms::fixef(m)[, 1]))
  expect_equal(.compute_variance_fixed(m, NULL), expected, tolerance = 1e-6)
})

test_that("get_variance, cumulative brms models have a residual variance of pi^2/3", {
  m <- suppressWarnings(download_model("brms_ordinal_2"))
  skip_if(is.null(m))
  out <- get_variance(m, verbose = FALSE)
  expect_false(is.null(out))
  expect_equal(out$var.distribution, pi^2 / 3, tolerance = 1e-8)
  expect_equal(out$var.residual, pi^2 / 3, tolerance = 1e-8)
  # the thresholds are not part of the variance of the linear predictor
  b <- brms::fixef(m)[c("treat", "period", "carry"), 1]
  x <- brms::standata(m)$X[, names(b)]
  expect_equal(out$var.fixed, stats::var(as.vector(x %*% b)), tolerance = 1e-6)
  expect_gt(out$var.random, 0)
})

test_that("get_variance, zero-inflated brms models return NULL", {
  m <- suppressWarnings(download_model("brms_zi_3"))
  skip_if(is.null(m))
  expect_message(
    {
      out <- get_variance(m, null_model = m)
    },
    regex = "zero-inflated and hurdle"
  )
  expect_null(out)
})

test_that("get_variance reports an automatic Bayesian null model fit", {
  m <- suppressWarnings(download_model("brms_mixed_8"))
  skip_if(is.null(m))
  fits <- 0L
  local_mocked_bindings(
    null_model = function(model, ...) {
      fits <<- fits + 1L
      model
    },
    .package = "insight"
  )

  expect_message(
    {
      out <- get_variance_distribution(m)
    },
    "Fitting a null model"
  )
  expect_gt(out, 0)
  expect_identical(fits, 1L)

  quiet <- expect_no_message(get_variance_distribution(m, verbose = FALSE))
  expect_identical(quiet, out)
  expect_identical(fits, 2L)

  supplied <- expect_no_message(get_variance_distribution(m, null_model = m))
  expect_identical(supplied, out)
  expect_no_message(get_variance_fixed(m))
  expect_identical(fits, 2L)
})
