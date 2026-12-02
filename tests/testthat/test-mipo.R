skip_on_cran()
skip_if_not_installed("mice")
skip_if_not_installed("nnet")

test_that("param", {
  set.seed(1234)
  d <- suppressWarnings(mice::ampute(mtcars)) ## Ampute mtcars and impute two data sets
  imp <- suppressWarnings(mice::mice(d$amp, m = 2, printFlag = FALSE))
  imp.l <- mice::complete(imp, action = "long")
  model <- list() ## Fit and pool models
  for (i in 1:2) {
    capture.output({
      model[[i]] <- nnet::multinom(cyl ~ disp + hp, data = imp.l, subset = .imp == i)
    })
  }
  pooled <- mice::pool(model)
  out1 <- get_parameters(pooled)
  out2 <- get_statistic(pooled)
  expect_identical(out1$Parameter, rep(c("(Intercept)", "disp", "hp"), 2))
  expect_identical(out2$Parameter, rep(c("(Intercept)", "disp", "hp"), 2))
  expect_identical(out1$Response, c("6", "6", "6", "8", "8", "8"))
  expect_identical(out2$Response, c("6", "6", "6", "8", "8", "8"))

  # The imputations, and so the pooled values, change with the version of mice
  # and can differ between platforms. We therefore compare the pooled values
  # with Rubin's rules from `mice::pool.scalar()`, applied to the same models.
  estimates <- vapply(model, function(m) as.vector(t(stats::coef(m))), numeric(6))
  se <- vapply(model, function(m) sqrt(diag(stats::vcov(m))), numeric(6))
  reference <- lapply(seq_len(nrow(estimates)), function(i) {
    mice::pool.scalar(estimates[i, ], se[i, ]^2)
  })
  qbar <- vapply(reference, function(i) i$qbar, numeric(1))
  pooled_se <- vapply(reference, function(i) sqrt(i$t), numeric(1))
  expect_equal(out1$Estimate, qbar, tolerance = 1e-6)
  expect_equal(out2$Statistic, qbar / pooled_se, tolerance = 1e-6)
  expect_identical(
    find_parameters(pooled),
    list(conditional = c("(Intercept)", "disp", "hp"))
  )
})
