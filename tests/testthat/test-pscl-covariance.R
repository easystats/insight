skip_if_not_installed("pscl")

data(bioChemists, package = "pscl")

test_that("hurdle covariance component names match parameters", {
  model <- pscl::hurdle(
    art ~ fem + mar + kid5 + ment | kid5 + phd,
    data = bioChemists
  )
  full <- stats::vcov(model)
  for (component in c("all", "conditional", "zero_inflated", "zi")) {
    parameters <- get_parameters(model, component = component)$Parameter
    expect_identical(
      get_varcov(model, component = component),
      full[parameters, parameters, drop = FALSE]
    )
  }
})

test_that("zeroinfl covariance keeps component names and single-coefficient matrices", {
  model <- pscl::zeroinfl(art ~ fem | 1, data = bioChemists)
  full <- stats::vcov(model)
  supplied <- full * 1.25

  for (component in c("all", "conditional", "zero_inflated", "zi")) {
    parameters <- get_parameters(model, component = component)$Parameter
    expect_identical(
      get_varcov(model, component = component),
      full[parameters, parameters, drop = FALSE]
    )
    expect_identical(
      get_varcov(model, component = component, vcov = supplied),
      supplied[parameters, parameters, drop = FALSE]
    )
  }
  expect_identical(get_varcov(model), get_varcov(model, component = "conditional"))
})

test_that("zeroinfl count predictions retain intervals with offsets and interactions", {
  data <- transform(bioChemists, count_kid5 = kid5, zero_ment = ment)
  model <- pscl::zeroinfl(
    art ~ count_kid5 * zero_ment + offset(log(phd + 1)) | 1,
    data = data
  )
  new_data <- head(data, 8)
  prediction <- as.data.frame(get_predicted(
    model,
    data = new_data,
    predict = "count"
  ))
  design <- stats::model.matrix(~ count_kid5 * zero_ment, data = new_data)
  variance <- rowSums((design %*% stats::vcov(model, model = "count")) * design)

  expect_equal(prediction$SE, unname(sqrt(variance)), tolerance = 1e-10)
  expect_true(all(prediction$CI_low < prediction$CI_high))
})
