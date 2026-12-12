skip_on_cran()
skip_if_not_installed("did")

data(mpdta, package = "did")
m <- suppressWarnings(did::att_gt(
  yname = "lemp",
  tname = "year",
  idname = "countyreal",
  gname = "first.treat",
  xformla = ~lpop,
  data = mpdta
))
es <- suppressWarnings(did::aggte(m, type = "dynamic"))
simple <- suppressWarnings(did::aggte(m, type = "simple"))

test_that("model_info and formula", {
  expect_true(model_info(m)$is_linear)
  expect_true(is_model_supported(m))
  expect_identical(find_response(m), "lemp")
  expect_identical(find_predictors(m, flatten = TRUE), "lpop")
  expect_identical(find_predictors(es, flatten = TRUE), "lpop")
  expect_identical(nrow(get_data(m)), nrow(mpdta))
})

test_that("parameters, statistic, varcov", {
  p <- get_parameters(m)
  expect_identical(nrow(p), length(m$att))
  expect_equal(p$Estimate, m$att, ignore_attr = TRUE)
  expect_identical(find_parameters(m, flatten = TRUE), p$Parameter)
  s <- get_statistic(m)
  expect_equal(s$Statistic, m$att / m$se, ignore_attr = TRUE)
  expect_identical(find_statistic(m), "z-statistic")
  expect_identical(dim(get_varcov(m)), c(length(m$att), length(m$att)))
  expect_identical(get_parameters(es)$Parameter, paste0("e", es$egt))
  expect_identical(get_parameters(simple)$Parameter, "ATT")
  expect_equal(get_parameters(simple)$Estimate, simple$overall.att)
  expect_equal(n_obs(m), 500)
})
