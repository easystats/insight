test_that("var_cov_to_sd_cor converts variances and covariances", {
  set.seed(1)
  v1 <- runif(50, 1, 2)
  v2 <- runif(50, 3, 4)
  cv <- runif(50, -0.5, 0.5)
  draws <- data.frame(
    `(Intercept)` = rnorm(50),
    `Sigma[g:(Intercept),(Intercept)]` = v1,
    `Sigma[g:x,(Intercept)]` = cv,
    `Sigma[g:x,x]` = v2,
    check.names = FALSE
  )
  out <- insight:::.var_cov_to_sd_cor(draws)
  expect_named(
    out,
    c("(Intercept)", "SD[g:(Intercept)]", "SD[g:x]", "Cor[g:x,(Intercept)]")
  )
  expect_equal(out[["SD[g:x]"]], sqrt(v2), tolerance = 1e-8)
  expect_equal(out[["Cor[g:x,(Intercept)]"]], cv / sqrt(v1 * v2), tolerance = 1e-8)
  expect_true(all(abs(out[["Cor[g:x,(Intercept)]"]]) <= 1))
  expect_identical(insight:::.var_cov_to_sd_cor(draws[1]), draws[1])
})

test_that("get_parameters.stanreg returns SD with var_cov_to_sd_cor", {
  skip_on_cran()
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("httr2")
  skip_if_not_installed("rstanarm")
  m <- insight::download_model("stanreg_lmerMod_1")
  skip_if(is.null(m))
  var <- get_parameters(m, effects = "random")
  sds <- get_parameters(m, effects = "random", var_cov_to_sd_cor = TRUE)
  expect_true("Sigma[gear:(Intercept),(Intercept)]" %in% colnames(var))
  expect_false(any(startsWith(colnames(sds), "Sigma[")))
  expect_equal(
    sds[["SD[gear:(Intercept)]"]],
    sqrt(var[["Sigma[gear:(Intercept),(Intercept)]"]]),
    tolerance = 1e-8
  )
})
