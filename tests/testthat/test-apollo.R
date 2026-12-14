skip_on_cran()
skip_if_not_installed("apollo")

# apollo inspects the model function for unqualified calls to its own functions
withr::local_package("apollo")

# apollo reads the model specification from the global environment
d <- apollo_modeChoiceData
d <- d[d$ID <= 150, ]
globals <- list(
  apollo_control = list(
    modelName = "MNL_test",
    indivID = "ID",
    outputDirectory = tempdir(),
    nCores = 1,
    noDiagnostics = TRUE
  ),
  database = d,
  apollo_beta = c(asc_bus = 0, asc_air = 0, b_time = 0, b_cost = 0, b_fixed = 0),
  apollo_fixed = "b_fixed"
)
for (nm in names(globals)) {
  assign(nm, globals[[nm]], envir = globalenv())
}
withr::defer(rm(list = names(globals), envir = globalenv()))

apollo_probabilities <- function(apollo_beta, apollo_inputs, functionality = "estimate") {
  apollo_attach(apollo_beta, apollo_inputs)
  on.exit(apollo_detach(apollo_beta, apollo_inputs))
  V <- list(
    car = b_time * time_car + b_cost * cost_car,
    bus = asc_bus + b_time * time_bus + b_cost * cost_bus,
    air = asc_air + b_time * time_air + b_cost * cost_air + b_fixed,
    rail = b_time * time_rail + b_cost * cost_rail
  )
  mnl_settings <- list(
    alternatives = c(car = 1, bus = 2, air = 3, rail = 4),
    avail = list(car = av_car, bus = av_bus, air = av_air, rail = av_rail),
    choiceVar = choice,
    utilities = V
  )
  P <- list(model = apollo_mnl(mnl_settings, functionality))
  P <- apollo_panelProd(P, apollo_inputs, functionality)
  P <- apollo_prepareProb(P, apollo_inputs, functionality)
  return(P)
}

invisible(utils::capture.output(
  apollo_inputs <- apollo_validateInputs()
))
invisible(utils::capture.output(m <- apollo_estimate(
  globals$apollo_beta,
  globals$apollo_fixed,
  apollo_probabilities,
  apollo_inputs,
  estimate_settings = list(hessianRoutine = "numDeriv", silent = TRUE, writeIter = FALSE)
)))
free <- c("asc_bus", "asc_air", "b_time", "b_cost")

test_that("model_info, apollo", {
  expect_true(model_info(m)$is_logit)
  expect_false(model_info(m)$is_categorical)
})

test_that("find_parameters and get_parameters, apollo", {
  # the fixed parameter has no standard error and is dropped
  expect_identical(find_parameters(m, flatten = TRUE), free)
  out <- get_parameters(m)
  expect_identical(out$Parameter, free)
  expect_equal(out$Estimate, unname(m$estimate[free]), tolerance = 1e-8)
})

test_that("get_varcov, apollo", {
  expect_equal(get_varcov(m), m$varcov, ignore_attr = TRUE, tolerance = 1e-8)
  expect_identical(rownames(get_varcov(m)), free)
  expect_equal(
    get_varcov(m, vcov = "robust"),
    m$robvarcov,
    ignore_attr = TRUE,
    tolerance = 1e-8
  )
  expect_false(isTRUE(all.equal(get_varcov(m), get_varcov(m, vcov = "robust"))))
  expect_error(get_varcov(m, vcov = "HC3"), regexp = "classical")
})

test_that("get_statistic and find_statistic, apollo", {
  expect_identical(find_statistic(m), "z-statistic")
  out <- get_statistic(m)
  expect_identical(out$Parameter, free)
  expect_equal(out$Statistic, unname(m$estimate[free] / m$se[free]), tolerance = 1e-8)
  out <- get_statistic(m, vcov = "robust")
  expect_equal(out$Statistic, unname(m$estimate[free] / m$robse[free]), tolerance = 1e-8)
})

test_that("n_obs and get_data, apollo", {
  expect_identical(n_obs(m), as.integer(nrow(d)))
  expect_null(get_data(m, verbose = FALSE))
  expect_warning(get_data(m), regexp = "not stored")
})
