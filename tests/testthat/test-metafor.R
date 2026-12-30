skip_if_not_installed("metafor")
skip_if_not_installed("metadat")

d <- data.frame(
  estimate = c(0.111, 0.245, 0.8, 1.1, 0.03),
  std.error = c(0.05, 0.111, 0.001, 0.2, 0.01)
)
mydat <<- d
model <- metafor::rma(yi = estimate, sei = std.error, data = mydat)

test_that("model_info", {
  expect_true(model_info(model)$is_linear)
  expect_true(model_info(model)$is_meta)
})

test_that("find_formula", {
  expect_equal(
    find_formula(model),
    list(conditional = estimate ~ 1),
    ignore_attr = TRUE
  )
})

out <- get_data(model)
test_that("get_data", {
  expect_equal(
    out$estimate,
    c(0.111, 0.245, 0.8, 1.1, 0.03),
    tolerance = 1e-3
  )
  expect_identical(dim(out), as.integer(c(5, 3)))
  expect_identical(colnames(out), c("estimate", "std.error", "Weights"))
})

out <- get_data(model, source = "mf")
test_that("get_data, modelframe", {
  expect_identical(dim(out), as.integer(c(5, 3)))
  expect_identical(colnames(out), c("estimate", "std.error", "Weights"))
})

data(dat.bcg, package = "metadat")
dat <- metafor::escalc(
  measure = "RR",
  ai = tpos,
  bi = tneg,
  ci = cpos,
  di = cneg,
  data = dat.bcg
)
dat$alloc <- ifelse(dat$alloc == "random", "random", "other")
model <- metafor::rma(yi, vi, mods = ~alloc, data = dat, digits = 3, slab = author)
test_that("get_data, modelframe", {
  expect_equal(
    find_formula(model),
    list(conditional = yi ~ alloc, dispersion = yi ~ alloc),
    ignore_attr = TRUE
  )
})

test_that("get_predicted, rma", {
  dat <- metafor::escalc(
    measure = "RR",
    ai = tpos,
    bi = tneg,
    ci = cpos,
    di = cneg,
    data = metadat::dat.bcg
  )
  m0 <- metafor::rma(yi, vi, data = dat)
  m1 <- metafor::rma(yi, vi, mods = ~ factor(alloc) + ablat, data = dat)
  ms <- metafor::rma(yi, vi, mods = ~ablat, scale = ~year, data = dat)
  nd <- data.frame(
    alloc = c("random", "alternate", "systematic"),
    ablat = c(10, 30, 50),
    year = c(1950, 1960, 1970)
  )
  cols <- c("Predicted", "SE", "CI_low", "CI_high")

  # without data: one row per study, also for intercept-only models
  for (m in list(m0, m1, ms)) {
    for (p in c("expectation", "prediction", "blup")) {
      out <- as.data.frame(get_predicted(m, predict = p))
      expect_identical(nrow(out), 13L)
      expect_named(out, cols, ignore.order = TRUE)
    }
  }
  expect_equal(
    as.data.frame(get_predicted(m1))$Predicted,
    as.vector(stats::fitted(m1)),
    tolerance = 1e-6,
    ignore_attr = TRUE
  )
  expect_equal(
    as.data.frame(get_predicted(m0, predict = "blup"))$Predicted,
    as.vector(metafor::blup(m0)$pred),
    tolerance = 1e-6,
    ignore_attr = TRUE
  )

  # with new data: uses the moderators
  out <- as.data.frame(get_predicted(m1, data = nd))
  ref <- stats::predict(
    m1,
    newmods = stats::model.matrix(
      ~ factor(alloc) + ablat,
      data = data.frame(
        alloc = factor(nd$alloc, levels = levels(factor(dat$alloc))),
        ablat = nd$ablat
      )
    )[, -1]
  )
  expect_identical(nrow(out), 3L)
  expect_equal(out$Predicted, as.vector(ref$pred), tolerance = 1e-6)
  expect_equal(out$CI_low, as.vector(ref$ci.lb), tolerance = 1e-6)

  mp <- metafor::rma(yi, vi, mods = ~poly(ablat, 2), data = dat)
  newmods <- stats::predict(stats::poly(dat$ablat, 2), newdata = nd$ablat)
  ref <- stats::predict(mp, newmods = unname(newmods))
  out <- as.data.frame(get_predicted(mp, data = nd))
  expect_equal(out$Predicted, as.vector(ref$pred), tolerance = 1e-6)

  out <- as.data.frame(get_predicted(ms, data = nd, predict = "prediction"))
  ref <- stats::predict(ms, newmods = nd$ablat, newscale = nd$year)
  expect_equal(out$Predicted, as.vector(ref$pred), tolerance = 1e-6)
  expect_equal(out$CI_low, as.vector(ref$pi.lb), tolerance = 1e-6)

  expect_identical(nrow(as.data.frame(get_predicted(m0, data = nd))), 3L)
  expect_error(get_predicted(m1, data = nd, predict = "blup"), regex = "only available")
})

test_that("get_predicted.rma with `transf`", {
  skip_if_not_installed("metafor")
  d <- metafor::escalc(
    measure = "RR",
    ai = tpos,
    bi = tneg,
    ci = cpos,
    di = cneg,
    data = metadat::dat.bcg
  )
  m <- metafor::rma(yi, vi, data = d)
  # reference: exponentiate the Wald interval of the log risk ratio
  b <- unname(m$beta[1])
  ci <- b + c(-1, 1) * stats::qnorm(0.975) * m$se

  out <- as.data.frame(get_predicted(m, transf = exp, ci = 0.95))
  expect_identical(nrow(out), nrow(d))
  expect_equal(out$Predicted, rep(exp(b), nrow(d)), tolerance = 1e-6)
  expect_equal(out$CI_low, rep(exp(ci[1]), nrow(d)), tolerance = 1e-6)
  expect_equal(out$CI_high, rep(exp(ci[2]), nrow(d)), tolerance = 1e-6)
  expect_true(all(is.na(out$SE)))

  # BLUPs: exponentiated bounds of the untransformed BLUPs
  ref <- as.data.frame(metafor::blup(m))
  out <- as.data.frame(get_predicted(m, predict = "blup", transf = exp, ci = 0.95))
  expect_equal(out$Predicted, exp(ref$pred), tolerance = 1e-6)
  expect_equal(out$CI_low, exp(ref$pi.lb), tolerance = 1e-6)
  expect_true(all(is.na(out$SE)))
})
