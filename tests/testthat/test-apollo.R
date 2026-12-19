skip_on_cran()
skip_if_not_installed("apollo")

# apollo inspects the model function for unqualified calls to its own functions
withr::local_package("apollo")

# apollo_estimate() leaves these objects in the global environment
withr::defer(rm(
  list = intersect(c("lastFuncGrad", "lastFuncParam"), ls(globalenv())),
  envir = globalenv()
))

d <- apollo_modeChoiceData
d <- d[d$ID <= 150, ]
control <- list(
  modelName = "MNL_test",
  indivID = "ID",
  outputDirectory = tempdir(),
  nCores = 1,
  noDiagnostics = TRUE
)
beta <- c(asc_bus = 0, asc_air = 0, b_time = 0, b_cost = 0, b_fixed = 0)
fixed <- "b_fixed"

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
  return(P)  # nolint: return_linter.
}

settings <- list(hessianRoutine = "numDeriv", silent = TRUE, writeIter = FALSE)
invisible(utils::capture.output({
  inputs <- apollo_validateInputs(
    apollo_beta = beta,
    apollo_fixed = fixed,
    database = d,
    apollo_control = control
  )
}))
invisible(utils::capture.output({
  m <- apollo_estimate(
    beta,
    fixed,
    apollo_probabilities,
    inputs,
    estimate_settings = settings
  )
}))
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

test_that("get_varcov indexes by parameter name, apollo", {
  m2 <- m
  perm <- rev(free)
  m2$robvarcov <- m$robvarcov[perm, perm]
  expect_equal(get_varcov(m2), m$robvarcov[free, free], tolerance = 1e-8)
})

test_that("get_varcov uses the bootstrap matrix by default, apollo", {
  m2 <- m
  m2$bootvarcov <- 2 * m$robvarcov
  expect_equal(get_varcov(m2), m2$bootvarcov, ignore_attr = TRUE, tolerance = 1e-8)
  expect_equal(get_varcov(m2, vcov = "bootstrap"), m2$bootvarcov, ignore_attr = TRUE)
  expect_equal(get_varcov(m2, vcov = "robust"), m$robvarcov, ignore_attr = TRUE)
})

test_that("get_varcov, apollo", {
  # default matches summary(): robust matrix, no bootstrap in this model
  expect_equal(get_varcov(m), m$robvarcov, ignore_attr = TRUE, tolerance = 1e-8)
  expect_identical(rownames(get_varcov(m)), free)
  expect_equal(
    get_varcov(m, vcov = "classical"),
    m$varcov,
    ignore_attr = TRUE,
    tolerance = 1e-8
  )
  expect_equal(
    get_varcov(m, vcov = "robust"),
    m$robvarcov,
    ignore_attr = TRUE,
    tolerance = 1e-8
  )
  expect_false(isTRUE(all.equal(get_varcov(m, vcov = "classical"), get_varcov(m))))
  expect_error(get_varcov(m, vcov = "bootstrap"), regexp = "not available")
  expect_error(get_varcov(m, vcov = "HC3"), regexp = "classical")
})

test_that("get_statistic and find_statistic, apollo", {
  expect_identical(find_statistic(m), "z-statistic")
  out <- get_statistic(m)
  expect_identical(out$Parameter, free)
  expect_equal(out$Statistic, unname(m$estimate[free] / m$robse[free]), tolerance = 1e-8)
  out <- get_statistic(m, vcov = "classical")
  expect_equal(out$Statistic, unname(m$estimate[free] / m$se[free]), tolerance = 1e-8)
  out <- get_statistic(m, vcov = "robust")
  expect_equal(out$Statistic, unname(m$estimate[free] / m$robse[free]), tolerance = 1e-8)
})

test_that("n_obs and get_data, apollo", {
  expect_identical(n_obs(m), as.integer(nrow(d)))
  expect_null(get_data(m, verbose = FALSE))
  expect_warning(get_data(m), regexp = "not stored")
})

test_that("model_info, apollo, mixed logit", {
  control_mixl <- control
  control_mixl$modelName <- "MIXL_test"
  control_mixl$mixing <- TRUE
  beta_mixl <- c(mu_b_time = -1, sigma_b_time = 0.1, b_cost = 0, asc_bus = 0)
  draws_settings <- list(
    interNDraws = 20,
    interUnifDraws = NULL,
    interNormDraws = "draws_time",
    intraDrawsType = "halton",
    intraNDraws = 0,
    intraUnifDraws = NULL,
    intraNormDraws = NULL
  )
  random_coeff <- function(apollo_beta, apollo_inputs) {
    randcoeff <- list()
    randcoeff[["b_time"]] <- mu_b_time + sigma_b_time * draws_time
    return(randcoeff)  # nolint: return_linter.
  }
  probabilities_mixl <- function(apollo_beta, apollo_inputs, functionality = "estimate") {
    apollo_attach(apollo_beta, apollo_inputs)
    on.exit(apollo_detach(apollo_beta, apollo_inputs))
    V <- list(
      car = b_time * time_car + b_cost * cost_car,
      bus = asc_bus + b_time * time_bus + b_cost * cost_bus
    )
    mnl_settings <- list(
      alternatives = c(car = 1, bus = 2),
      avail = list(car = av_car, bus = av_bus),
      choiceVar = choice,
      utilities = V
    )
    P <- list(model = apollo_mnl(mnl_settings, functionality))
    P <- apollo_panelProd(P, apollo_inputs, functionality)
    P <- apollo_avgInterDraws(P, apollo_inputs, functionality)
    P <- apollo_prepareProb(P, apollo_inputs, functionality)
    return(P)  # nolint: return_linter.
  }
  d_mixl <- d[d$choice %in% 1:2 & d$av_car == 1 & d$av_bus == 1, ]
  invisible(utils::capture.output({
    inputs_mixl <- apollo_validateInputs(
      apollo_beta = beta_mixl,
      apollo_fixed = character(0),
      database = d_mixl,
      apollo_control = control_mixl,
      apollo_draws = draws_settings,
      apollo_randCoeff = random_coeff
    )
  }))
  invisible(utils::capture.output({
    m_mixl <- apollo_estimate(
      beta_mixl,
      character(0),
      probabilities_mixl,
      inputs_mixl,
      estimate_settings = settings
    )
  }))
  expect_identical(unname(m_mixl$modelTypeList), "MNL")
  info <- model_info(m_mixl)
  expect_false(info$is_logit)
  expect_false(info$is_binomial)
  expect_identical(find_parameters(m_mixl, flatten = TRUE), names(beta_mixl))
})

test_that("model_info, apollo, nested logit", {
  control_nl <- control
  control_nl$modelName <- "NL_test"
  beta_nl <- c(asc_bus = 0, b_time = 0, b_cost = 0, lambda_PT = 0.9)
  probabilities_nl <- function(apollo_beta, apollo_inputs, functionality = "estimate") {
    apollo_attach(apollo_beta, apollo_inputs)
    on.exit(apollo_detach(apollo_beta, apollo_inputs))
    V <- list(
      car = b_time * time_car + b_cost * cost_car,
      bus = asc_bus + b_time * time_bus + b_cost * cost_bus,
      rail = b_time * time_rail + b_cost * cost_rail
    )
    nl_settings <- list(
      alternatives = c(car = 1, bus = 2, rail = 4),
      avail = list(car = av_car, bus = av_bus, rail = av_rail),
      choiceVar = choice,
      utilities = V,
      nlNests = list(root = 1, PT = lambda_PT),
      nlStructure = list(root = c("car", "PT"), PT = c("bus", "rail"))
    )
    P <- list(model = apollo_nl(nl_settings, functionality))
    P <- apollo_panelProd(P, apollo_inputs, functionality)
    P <- apollo_prepareProb(P, apollo_inputs, functionality)
    return(P)  # nolint: return_linter.
  }
  d_nl <- d[d$choice %in% c(1, 2, 4), ]
  inputs_nl <- withr::with_output_sink(
    nullfile(),
    apollo_validateInputs(
      apollo_beta = beta_nl,
      apollo_fixed = character(0),
      database = d_nl,
      apollo_control = control_nl
    )
  )
  m_nl <- withr::with_output_sink(
    nullfile(),
    apollo_estimate(
      beta_nl,
      character(0),
      probabilities_nl,
      inputs_nl,
      estimate_settings = settings
    )
  )
  expect_identical(unname(m_nl$modelTypeList), "NL")
  # the nesting parameter lambda_PT is not a logit coefficient
  expect_false(model_info(m_nl)$is_logit)
  expect_identical(find_parameters(m_nl, flatten = TRUE), names(beta_nl))
})
