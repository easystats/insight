test_that("get_parameters supports individual fable coefficient tables", {
  method_table <- get(".__S3MethodsTable__.", envir = asNamespace("stats"))
  registerS3method(
    "coef",
    "insight_fable_fit",
    function(object) object$coefficients,
    envir = asNamespace("stats")
  )
  on.exit(rm("coef.insight_fable_fit", envir = method_table), add = TRUE)

  fit <- function(coefficients) {
    structure(list(coefficients = coefficients), class = c("insight_fable_fit", "mdl_ts"))
  }

  coefficients <- data.frame(term = c("(Intercept)", "`x name`"), estimate = c(4, 2), std.error = c(0.1, 0.3))
  expected <- data.frame(Parameter = c("(Intercept)", "x name"), Estimate = c(4, 2))
  expect_identical(get_parameters(fit(coefficients), verbose = FALSE, effects = "fixed"), expected)
  expect_identical(
    get_parameters(fit(data.frame())),
    data.frame(Parameter = character(), Estimate = numeric())
  )

  coefficients$.response <- c("a", "b")
  expected$Response <- c("a", "b")
  expect_identical(get_parameters(fit(coefficients)), expected)
  expect_null(get_parameters(fit(data.frame(term = "x")), verbose = FALSE))
})
