skip_on_cran()
skip_if_not_installed("saemix")

suppressMessages(suppressWarnings(library(saemix)))
data(theo.saemix, package = "saemix")
sd <- saemixData(
  name.data = theo.saemix,
  name.group = "Id",
  name.predictors = c("Dose", "Time"),
  name.response = "Concentration",
  verbose = FALSE
)
model1cpt <- function(psi, id, xidep) {
  dose <- xidep[, 1]
  tim <- xidep[, 2]
  ka <- psi[id, 1]
  V <- psi[id, 2]
  CL <- psi[id, 3]
  k <- CL / V
  dose * ka / (V * (ka - k)) * (exp(-k * tim) - exp(-ka * tim))
}
sm <- saemixModel(
  model = model1cpt,
  psi0 = c(ka = 1, V = 20, CL = 0.5),
  verbose = FALSE
)
capture.output(m1 <- suppressMessages(suppressWarnings(saemix(
  sm,
  sd,
  saemixControl(
    map = FALSE,
    fim = TRUE,
    ll.is = FALSE,
    displayProgress = FALSE,
    save = FALSE,
    save.graphs = FALSE,
    seed = 632545,
    nbiter.saemix = c(30, 15)
  )
))))

test_that("model_info", {
  expect_true(is_model(m1))
  expect_true(is_model_supported(m1))
  info <- model_info(m1)
  expect_true(info$is_mixed)
  expect_true(info$is_nonlinear)
  expect_false(info$is_linear)
})

test_that("find_formula, find_response, find_predictors, find_random", {
  f <- find_formula(m1)
  expect_identical(f$conditional, Concentration ~ Dose + Time, ignore_attr = TRUE)
  expect_identical(find_response(m1), "Concentration")
  expect_identical(find_predictors(m1, flatten = TRUE), c("Dose", "Time"))
  expect_identical(find_random(m1, flatten = TRUE), "Id")
})

test_that("find_parameters, get_parameters", {
  expect_identical(find_parameters(m1, effects = "fixed")$conditional, c("ka", "V", "CL"))
  expect_identical(
    find_parameters(m1)$random,
    c("omega2.ka", "omega2.V", "omega2.CL")
  )
  p <- get_parameters(m1)
  expect_identical(p$Parameter, c("ka", "V", "CL"))
  expect_equal(p$Estimate, unname(m1@results@fixed.effects), tolerance = 1e-6)
  expect_identical(nrow(get_parameters(m1, effects = "random")), 3L)
})

test_that("get_data, n_obs, links", {
  d <- get_data(m1)
  expect_identical(nrow(d), 120L)
  expect_true(all(c("Id", "Dose", "Time", "Concentration") %in% colnames(d)))
  expect_identical(n_obs(m1), 120L)
  expect_equal(link_inverse(m1)(2), 2, ignore_attr = TRUE)
  expect_equal(link_function(m1)(2), 2, ignore_attr = TRUE)
})
