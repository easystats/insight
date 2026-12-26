skip_on_cran()
skip_on_os(c("mac", "linux"))
skip_if_not_installed("MCMCglmm")

# see https://github.com/georgheinze/logistf/pull/54
skip_if(
  "as.character.formula" %in% methods(as.character),
  "Package `logistf` is loaded and breaks `MCMCglmm::MCMCglmm()`"
)

data(PlodiaPO, package = "MCMCglmm")
mod_mcmcglmm <- MCMCglmm::MCMCglmm(
  PO ~ plate,
  random = ~FSfamily,
  data = PlodiaPO,
  verbose = FALSE,
  nitt = 1300,
  burnin = 300,
  thin = 1
)

test_that("model_info", {
  expect_true(model_info(mod_mcmcglmm)$is_mixed)
  expect_true(model_info(mod_mcmcglmm)$is_linear)
})

test_that("find_predictors", {
  expect_identical(find_predictors(mod_mcmcglmm), list(conditional = "plate"))
  expect_identical(find_predictors(mod_mcmcglmm, flatten = TRUE), "plate")
  expect_identical(
    find_predictors(mod_mcmcglmm, effects = "random"),
    list(random = "FSfamily")
  )
})

test_that("find_random", {
  expect_equal(find_random(mod_mcmcglmm), list(random = "FSfamily"))
})

test_that("get_random", {
  expect_equal(
    get_random(mod_mcmcglmm),
    data.frame(FSfamily = PlodiaPO$FSfamily),
    ignore_attr = TRUE
  )
})

test_that("find_response", {
  expect_identical(find_response(mod_mcmcglmm), "PO")
})

test_that("get_response", {
  expect_equal(get_response(mod_mcmcglmm), PlodiaPO$PO)
})

test_that("get_predictors", {
  expect_equal(colnames(get_predictors(mod_mcmcglmm)), "plate")
})

test_that("link_inverse", {
  expect_equal(link_inverse(mod_mcmcglmm)(0.5), 0.5, tolerance = 1e-1)
})

test_that("get_data", {
  expect_equal(nrow(get_data(mod_mcmcglmm, verbose = FALSE)), 511)
  expect_equal(
    colnames(get_data(mod_mcmcglmm, verbose = FALSE)),
    c("FSfamily", "PO", "plate")
  )
})

test_that("get_data, reserved variable `trait` in the random part", {
  set.seed(123)
  d_trait <- data.frame(
    y = factor(sample(letters[1:4], 200, replace = TRUE)),
    x = rnorm(200),
    g = factor(sample(LETTERS[1:5], 200, replace = TRUE))
  )
  # the data is recovered from the global environment
  assign("d_trait", d_trait, envir = .GlobalEnv)
  withr::defer(rm("d_trait", envir = .GlobalEnv))
  m <- MCMCglmm::MCMCglmm(
    y ~ x,
    random = ~ idh(trait):g,
    rcov = ~ idh(trait):units,
    family = "categorical",
    data = d_trait,
    verbose = FALSE,
    nitt = 1300,
    burnin = 300,
    thin = 1,
    prior = list(
      R = list(V = diag(3), nu = 3),
      G = list(G1 = list(V = diag(3), nu = 3))
    )
  )
  out <- get_data(m, verbose = FALSE)
  expect_identical(out$y, d_trait$y)
  expect_true(all(c("y", "x", "g") %in% colnames(out)))
  expect_false("trait" %in% colnames(out))
  expect_identical(colnames(get_data(m, effects = "random", verbose = FALSE)), "g")
})

test_that("find_formula", {
  expect_length(find_formula(mod_mcmcglmm), 2)
  expect_equal(
    find_formula(mod_mcmcglmm),
    list(
      conditional = as.formula("PO ~ plate"),
      random = as.formula("~FSfamily")
    ),
    ignore_attr = TRUE
  )
})

test_that("find_terms", {
  expect_equal(
    find_terms(mod_mcmcglmm),
    list(
      response = "PO",
      conditional = "plate",
      random = "FSfamily"
    )
  )
  expect_equal(find_terms(mod_mcmcglmm, flatten = TRUE), c("PO", "plate", "FSfamily"))
})

test_that("n_obs", {
  expect_identical(n_obs(mod_mcmcglmm), nrow(PlodiaPO))
  data(BTdata, package = "MCMCglmm", envir = environment())
  set.seed(123)
  m <- MCMCglmm::MCMCglmm(
    cbind(tarsus, back) ~ trait - 1,
    rcov = ~ us(trait):units,
    family = c("gaussian", "gaussian"),
    data = BTdata,
    verbose = FALSE,
    nitt = 1300,
    burnin = 300
  )
  expect_identical(n_obs(m), nrow(BTdata))

  # heterogeneous residual structure: one residual term per group
  d <- BTdata[1:200, ]
  d$grp <- factor(rep(c("a", "b"), 100))
  m <- MCMCglmm::MCMCglmm(
    tarsus ~ sex,
    rcov = ~ idh(grp):units,
    data = d,
    verbose = FALSE,
    nitt = 1300,
    burnin = 300
  )
  expect_identical(n_obs(m), 200L)
  m <- MCMCglmm::MCMCglmm(
    cbind(tarsus, back) ~ trait - 1,
    rcov = ~ idh(trait:grp):units,
    family = c("gaussian", "gaussian"),
    data = d,
    verbose = FALSE,
    nitt = 1300,
    burnin = 300
  )
  expect_identical(n_obs(m), 200L)
  # categorical response with J - 1 traits
  d$cat <- factor(rep(c("x", "y", "z"), length.out = 200))
  m <- MCMCglmm::MCMCglmm(
    cat ~ trait - 1,
    rcov = ~ us(trait):units,
    family = "categorical",
    data = d,
    prior = list(R = list(V = diag(2), fix = 1)),
    verbose = FALSE,
    nitt = 1300,
    burnin = 300
  )
  expect_identical(n_obs(m), 200L)
  # multivariate model without "trait" in the fixed effects
  m <- MCMCglmm::MCMCglmm(
    cbind(tarsus, back) ~ 1,
    rcov = ~ us(trait):units,
    family = c("gaussian", "gaussian"),
    data = d,
    verbose = FALSE,
    nitt = 1300,
    burnin = 300
  )
  expect_identical(n_obs(m), 200L)
  # predictor name that starts with "trait"
  d$traitscore <- d$back
  m <- MCMCglmm::MCMCglmm(
    tarsus ~ traitscore,
    data = d,
    verbose = FALSE,
    nitt = 1300,
    burnin = 300
  )
  expect_identical(n_obs(m), 200L)
})

test_that("linkfun", {
  expect_equal(link_function(mod_mcmcglmm)(0.5), 0.5, tolerance = 1e-1)
})

test_that("find_parameters", {
  expect_equal(
    find_parameters(mod_mcmcglmm),
    list(
      conditional = c("(Intercept)", "plate"),
      random = "FSfamily"
    )
  )
  expect_equal(nrow(get_parameters(mod_mcmcglmm, summary = TRUE)), 2)
  expect_equal(nrow(get_parameters(mod_mcmcglmm, summary = FALSE)), 1000)
  expect_equal(
    get_parameters(mod_mcmcglmm, summary = TRUE)$Parameter,
    c("(Intercept)", "plate")
  )
  expect_equal(
    colnames(get_parameters(mod_mcmcglmm, summary = FALSE)),
    c("(Intercept)", "plate")
  )
  expect_equal(
    get_parameters(mod_mcmcglmm, effects = "random", summary = TRUE)$Parameter,
    "FSfamily"
  )
})

test_that("is_multivariate", {
  expect_false(is_multivariate(mod_mcmcglmm))
})

test_that("find_statistic", {
  expect_null(find_statistic(mod_mcmcglmm))
})

test_that("model_info, categorical response with several traits", {
  set.seed(123)
  d <- data.frame(
    y = factor(sample(letters[1:4], 200, replace = TRUE)),
    x = rnorm(200)
  )
  m <- MCMCglmm::MCMCglmm(
    y ~ x,
    rcov = ~ idh(trait):units,
    family = "categorical",
    data = d,
    verbose = FALSE,
    nitt = 1300,
    burnin = 300,
    thin = 1,
    prior = list(R = list(V = diag(3), nu = 3))
  )
  out <- model_info(m)
  expect_true(out$is_multinomial)
  expect_true(out$is_categorical)
  expect_false(out$is_binomial)
  expect_identical(out$family, "categorical")
})

test_that("model_info, different families per response", {
  set.seed(123)
  d <- data.frame(z = rnorm(200), cnt = rpois(200, 3), x = rnorm(200))
  m <- MCMCglmm::MCMCglmm(
    cbind(z, cnt) ~ trait - 1 + trait:x,
    rcov = ~ idh(trait):units,
    family = c("gaussian", "poisson"),
    data = d,
    verbose = FALSE,
    nitt = 1300,
    burnin = 300,
    thin = 1
  )
  expect_error(model_info(m), regex = "different families")
})
