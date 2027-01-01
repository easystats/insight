skip_on_cran()
skip_if_not_installed("ordinal")

data(wine, package = "ordinal")
X <- model.matrix(~ temp + contact, wine)[, -1]

test_that("link functions, ordinal_weightit", {
  skip_if_not_installed("WeightIt")
  for (link in c("logit", "probit", "cloglog", "loglog", "cauchit")) {
    m <- WeightIt::ordinal_weightit(rating ~ temp + contact, data = wine, link = link)
    linkinv <- link_inverse(m)
    expect_equal(link_function(m)(linkinv(0.7)), 0.7, tolerance = 1e-6)
    expect_identical(model_info(m)$link_function, link)
    # thresholds are the last coefficients
    cf <- coef(m)
    eta <- drop(X %*% cf[colnames(X)])
    thresholds <- cf[setdiff(names(cf), colnames(X))]
    expect_equal(
      linkinv(outer(-eta, thresholds, "+")),
      t(apply(fitted(m), 1, cumsum))[, 1:4],
      tolerance = 1e-6,
      ignore_attr = TRUE
    )
  }
})

test_that("link functions, mixor", {
  for (link in c("logit", "probit", "cloglog")) {
    m <- structure(list(link = link), class = "mixor")
    expect_equal(
      link_inverse(m)(0.7),
      stats::make.link(link)$linkinv(0.7),
      tolerance = 1e-6
    )
    expect_equal(link_function(m)(link_inverse(m)(0.7)), 0.7, tolerance = 1e-6)
  }
})
