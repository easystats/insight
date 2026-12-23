test_that("Issue #612: factor padding", {
  # stats::model.matrix() breaks on contrasts when a column of `data` has
  # only 1 factor level

  # no factor
  mod <- glm(vs ~ cyl, data = mtcars, family = binomial)
  mm <- get_modelmatrix(mod)
  expect_identical(nrow(mm), 32L)
  mm <- get_modelmatrix(mod, data = mtcars)
  expect_identical(nrow(mm), 32L)
  mm <- get_modelmatrix(mod, data = head(mtcars))
  expect_identical(nrow(mm), 6L)

  # one factor
  dat <- mtcars
  dat$cyl <- factor(dat$cyl)
  mod <- glm(vs ~ cyl, data = dat, family = binomial)

  # no data argument
  mm <- get_modelmatrix(mod)
  expect_identical(nrow(mm), 32L)

  # enough factor levels
  mm <- get_modelmatrix(mod, data = head(dat))
  expect_identical(nrow(mm), 6L)

  # not enough factor levels
  mm <- get_modelmatrix(mod, data = dat[3, ])
  expect_identical(nrow(mm), 1L)
})


# iv_robust --------------------------------------------------------------
# =========================================================================

test_that("get_modelmatrix - iv_robust", {
  skip_if_not_installed("ivreg")
  skip_if_not_installed("estimatr")
  data(Kmenta, package = "ivreg")

  x <- estimatr::iv_robust(Q ~ P + D | D + F + A, se_type = "stata", data = Kmenta)

  out1 <- get_modelmatrix(x)
  out2 <- model.matrix(terms(x), data = Kmenta)
  expect_equal(out1, out2, tolerance = 1e-3, ignore_attr = TRUE)

  out1 <- get_modelmatrix(x, data = get_datagrid(x, by = "P"))
  out2 <- model.matrix(
    terms(x),
    data = get_datagrid(x, by = "P", include_response = TRUE)
  )
  expect_equal(out1, out2, tolerance = 1e-3, ignore_attr = TRUE)
  expect_identical(nrow(get_datagrid(x, by = "P")), nrow(out2))
})


# ivreg --------------------------------------------------------------
# ====================================================================

test_that("get_modelmatrix - ivreg", {
  skip_if(getRversion() < "4.2.0")
  skip_if_not_installed("ivreg")
  data(Kmenta, package = "ivreg")
  d_kmenta <<- Kmenta

  set.seed(15)
  x <- ivreg::ivreg(Q ~ P + D | D + F + A, data = d_kmenta)

  out1 <- get_modelmatrix(x)
  # not `model.matrix(x)`: AER registers its own method for ivreg objects,
  # which masks the method of ivreg when AER is loaded later
  out2 <- model.matrix(terms(x), data = d_kmenta)
  expect_equal(out1, out2, tolerance = 1e-3, ignore_attr = TRUE)

  out1 <- get_modelmatrix(x, data = get_datagrid(x, by = "P"))
  out2 <- model.matrix(
    terms(x),
    data = get_datagrid(x, by = "P", include_response = TRUE)
  )
  expect_equal(out1, out2, tolerance = 1e-3, ignore_attr = TRUE)
  expect_identical(nrow(get_datagrid(x, by = "P")), nrow(out2))
})


# ivreg --------------------------------------------------------------
# ====================================================================

test_that("get_modelmatrix - lm_robust", {
  skip_if_not_installed("estimatr")

  set.seed(15)
  N <- 1:40
  dat <<- data.frame(
    N = N,
    y = rpois(N, lambda = 4),
    x = rnorm(N),
    z = rbinom(N, 1, prob = 0.4)
  )

  x <- estimatr::lm_robust(y ~ x + z, data = dat)

  out1 <- get_modelmatrix(x)
  out2 <- model.matrix(x, data = dat)
  expect_equal(out1, out2, tolerance = 1e-3, ignore_attr = TRUE)

  out1 <- get_modelmatrix(x, data = get_datagrid(x, by = "x"))
  out2 <- model.matrix(x, data = get_datagrid(x, by = "x", include_response = TRUE))
  expect_equal(out1, out2, tolerance = 1e-3, ignore_attr = TRUE)
  expect_identical(nrow(get_datagrid(x, by = "x")), nrow(out2))
})


test_that("Issue #693", {
  set.seed(12345)
  n <- 500
  x <- sample.int(3, n, replace = TRUE)
  w <- sample.int(4, n, replace = TRUE)
  y <- rnorm(n)
  z <- as.numeric(x + y + rlogis(n) > 1.5)
  dat <<- data.frame(x = factor(x), w = factor(w), y = y, z = z)
  m <- glm(z ~ x + w + y, family = binomial, data = dat)
  nd <- head(dat, 2)
  mm <- get_modelmatrix(m, data = head(dat, 1))
  expect_true(all(c("x2", "x3", "w2", "w3", "w4") %in% colnames(mm)))
})


test_that("get_modelmatrix - lme uses model contrasts, Issue #483", {
  skip_if_not_installed("nlme")
  d <- mtcars
  d$cyl <- factor(d$cyl)
  m <- nlme::lme(
    mpg ~ cyl,
    data = d,
    random = ~ 1 | gear,
    contrasts = list(cyl = contr.sum)
  )
  expected <- stats::model.matrix(
    ~cyl,
    data = d,
    contrasts.arg = list(cyl = contr.sum)
  )
  out <- get_modelmatrix(m)
  expect_identical(colnames(out), c("(Intercept)", "cyl1", "cyl2"))
  expect_equal(out, expected, ignore_attr = TRUE)
  expect_identical(colnames(out), names(nlme::fixef(m)))

  # new data keeps the model contrasts
  out <- get_modelmatrix(m, data = head(d, 5))
  expect_equal(out, head(expected, 5), ignore_attr = TRUE)

  # new data with only some of the factor levels
  nd <- data.frame(mpg = 0, cyl = c("6", "8"), gear = 4)
  out <- get_modelmatrix(m, data = nd)
  expect_equal(out, expected[c(1, 5), ], ignore_attr = TRUE)

  # user-provided contrasts, also NULL, replace the model contrasts
  out <- get_modelmatrix(m, contrasts.arg = NULL)
  expect_identical(colnames(out), c("(Intercept)", "cyl6", "cyl8"))

  # default contrasts are unchanged
  m <- nlme::lme(mpg ~ cyl, data = d, random = ~ 1 | gear)
  out <- get_modelmatrix(m)
  expect_identical(colnames(out), c("(Intercept)", "cyl6", "cyl8"))
})


test_that("get_modelmatrix - lme, new data with character predictor", {
  skip_if_not_installed("nlme")
  d <- mtcars
  d$cyl <- as.character(d$cyl)
  m <- nlme::lme(mpg ~ cyl, data = d, random = ~ 1 | gear)
  expected <- stats::model.matrix(~cyl, data = d)
  # new data with only some of the levels
  nd <- data.frame(mpg = 0, cyl = c("6", "8"), gear = 4)
  out <- get_modelmatrix(m, data = nd)
  expect_identical(colnames(out), c("(Intercept)", "cyl6", "cyl8"))
  expect_equal(out, expected[c(1, 5), ], ignore_attr = TRUE)
})


test_that("get_modelmatrix - lme ignores model.matrix() methods for lme objects", {
  skip_if_not_installed("nlme")
  # MuMIn registers a model.matrix() method for lme objects that ignores the
  # `data` and `contrasts.arg` arguments
  local_mocked_s3_method(
    "model.matrix",
    "lme",
    function(object, ...) stop("model.matrix.lme() was called", call. = FALSE)
  )
  d_lme <- mtcars
  d_lme$cyl <- factor(d_lme$cyl)
  m <- nlme::lme(
    mpg ~ cyl,
    data = d_lme,
    random = ~ 1 | gear,
    contrasts = list(cyl = contr.sum)
  )
  expected <- stats::model.matrix(
    ~cyl,
    data = d_lme,
    contrasts.arg = list(cyl = contr.sum)
  )
  out <- get_modelmatrix(m, data = head(d_lme, 5))
  expect_equal(out, head(expected, 5), ignore_attr = TRUE)
})


test_that("get_modelmatrix - lme, new data keeps the basis of poly()", {
  skip_if_not_installed("nlme")
  d_lme <- mtcars
  d_lme$cyl <- factor(d_lme$cyl)
  expected <- stats::model.matrix(stats::lm(mpg ~ poly(wt, 2) + cyl, data = d_lme))
  m <- nlme::lme(mpg ~ poly(wt, 2) + cyl, data = d_lme, random = ~ 1 | gear)
  out <- get_modelmatrix(m, data = head(d_lme, 5))
  expect_identical(colnames(out), colnames(expected))
  expect_equal(out, head(expected, 5), ignore_attr = TRUE)
})


test_that("get_modelmatrix works with NA columns, Issue #1147", {
  skip_if(getRversion() < "4.5.0")
  data(penguins)
  mod <- lm(flipper_len ~ bill_dep * sex, data = penguins, weights = body_mass)
  nd <- get_datagrid(mod)
  nd$flipper_len <- 0
  out <- get_modelmatrix(mod, data = nd)

  expect_identical(
    colnames(out),
    c("(Intercept)", "bill_dep", "sexmale", "bill_dep:sexmale")
  )
  # grid points outside the range of males (14.1 to 21.5) are dropped
  expect_shape(out, dim = c(17L, 4L))

  # these examples should work without error
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("modelbased")

  mod_tmb <- glmmTMB::glmmTMB(
    flipper_len ~ bill_dep * sex,
    data = penguins
  )
  expect_silent(modelbased::estimate_relation(mod_tmb, by = c("bill_dep", "sex")))

  mod_tmb <- glmmTMB::glmmTMB(
    flipper_len ~ bill_dep * sex,
    data = penguins,
    weights = body_mass
  )
  expect_silent(modelbased::estimate_relation(mod_tmb, by = c("bill_dep", "sex")))
})


# clmm and brmsfit: model contrasts, new data, user contrasts, Issue #1237 ----

# compare column names, then values of the plain matrices
expect_modelmatrix <- function(out, expected, info = NULL) {
  expect_identical(colnames(out), colnames(expected), info = info)
  plain <- function(x) matrix(as.vector(x), nrow = nrow(x), ncol = ncol(x))
  expect_equal(plain(out), plain(expected), info = info)
}

clmm_fixture <- function() {
  w2 <- ordinal::wine
  w2$ch <- as.character(w2$contact)
  m_c <- ordinal::clmm(
    rating ~ temp + ch + (1 | judge),
    data = w2,
    contrasts = list(temp = "contr.sum")
  )
  list(data = w2, model = m_c)
}

# not `d`: test-coxme.R leaves a global `d`
brms_fixture <- function() {
  d_brms <- mtcars
  d_brms$cyl <- factor(d_brms$cyl)
  contrasts(d_brms$cyl) <- contr.sum(3)
  m_b <- suppressMessages(suppressWarnings(
    brms::brm(mpg ~ cyl + wt, data = d_brms, empty = TRUE)
  ))
  list(data = d_brms, model = m_b)
}

test_that("get_modelmatrix - clmm with sum contrasts, no data", {
  skip_if_not_installed("ordinal")
  fx <- clmm_fixture()
  expected <- stats::model.matrix(
    ~ temp + ch,
    fx$data,
    contrasts.arg = list(temp = "contr.sum")
  )
  expect_modelmatrix(get_modelmatrix(fx$model), expected)
})

test_that("get_variance - clmm var.fixed with sum contrasts equals default contrasts", {
  skip_if_not_installed("ordinal")
  fx <- clmm_fixture()
  m_default <- ordinal::clmm(rating ~ temp + ch + (1 | judge), data = fx$data)
  out <- get_variance(fx$model)
  ref <- get_variance(m_default)
  expect_equal(out$var.fixed, ref$var.fixed, tolerance = 1e-4)
})

test_that("get_modelmatrix - clmm, new data with a subset of levels", {
  skip_if_not_installed("ordinal")
  fx <- clmm_fixture()
  s <- fx$data$temp == "cold" & fx$data$ch == "no"
  expected <- get_modelmatrix(fx$model)[which(s), , drop = FALSE]
  nd <- droplevels(fx$data[s, ])
  expect_modelmatrix(get_modelmatrix(fx$model, data = nd), expected)
  # without the response column
  nd$rating <- NULL
  expect_modelmatrix(get_modelmatrix(fx$model, data = nd), expected)
})

test_that("get_modelmatrix - brmsfit with sum contrasts, new data with a subset of levels", {
  skip_if_not_installed("brms")
  fx <- brms_fixture()
  expect_modelmatrix(
    get_modelmatrix(fx$model),
    stats::model.matrix(~ cyl + wt, fx$data, contrasts.arg = list(cyl = "contr.sum"))
  )
  s <- fx$data$cyl %in% c("4", "6")
  expected <- get_modelmatrix(fx$model)[which(s), , drop = FALSE]
  nd <- droplevels(fx$data[s, ])
  expect_modelmatrix(get_modelmatrix(fx$model, data = nd), expected)
  # factor re-made with all levels and no contrasts attribute
  nd$cyl <- factor(as.character(nd$cyl), levels = levels(fx$data$cyl))
  expect_modelmatrix(get_modelmatrix(fx$model, data = nd), expected)
})

test_that("get_modelmatrix - brmsfit, user contrasts replace model contrasts", {
  skip_if_not_installed("brms")
  fx <- brms_fixture()
  expected <- stats::model.matrix(
    ~ cyl + wt,
    fx$data,
    contrasts.arg = list(cyl = "contr.helmert")
  )
  expect_no_warning({
    out <- get_modelmatrix(fx$model, contrasts.arg = list(cyl = "contr.helmert"))
  })
  expect_modelmatrix(out, expected)
})

test_that("get_modelmatrix - brmsfit, no warning for contrasts of a grouping factor", {
  skip_if_not_installed("brms")
  d_brms <- mtcars
  d_brms$cyl <- factor(d_brms$cyl)
  contrasts(d_brms$cyl) <- contr.sum(3)
  m <- suppressMessages(suppressWarnings(
    brms::brm(mpg ~ wt + (1 | cyl), data = d_brms, empty = TRUE)
  ))
  expect_no_warning({
    out <- get_modelmatrix(m)
  })
  expect_identical(colnames(out), c("(Intercept)", "wt"))
})


# brmsfit: terms of the population-level formula, Issue #1307 ----

brms_sleep_data <- function() {
  set.seed(1307)
  d_sleep <- lme4::sleepstudy
  n <- nrow(d_sleep)
  d_sleep$grp <- factor(rep_len(c("a", "b", "c"), n))
  d_sleep$g2 <- factor(
    sample(c("c-d", "a b", "e/f"), n, replace = TRUE),
    levels = c("c-d", "a b", "e/f")
  )
  d_sleep$ord <- factor(
    sample(c("lo", "mid", "hi"), n, replace = TRUE),
    levels = c("lo", "mid", "hi"),
    ordered = TRUE
  )
  d_sleep$z <- rnorm(n)
  d_sleep$sdx <- runif(n, 0.1, 1)
  d_sleep
}

brms_rhs_fit <- function(rhs, d_fit) {
  suppressMessages(suppressWarnings(brms::brm(
    stats::as.formula(paste("Reaction ~", rhs)),
    data = d_fit,
    empty = TRUE
  )))
}

# brms names the intercept column "Intercept", insight keeps "(Intercept)"
standata_x <- function(model, ...) {
  out <- brms::standata(model, ...)$X
  colnames(out)[colnames(out) == "Intercept"] <- "(Intercept)"
  out
}

test_that("get_modelmatrix - brmsfit, interactions and transformations", {
  skip_if_not_installed("brms")
  skip_if_not_installed("lme4")
  d_sleep <- brms_sleep_data()
  rhs <- c(
    "Days * grp",
    "grp / Days",
    "poly(Days, 2) * grp",
    "poly(Days, degree = 2) * grp",
    "log(Days + 1) + grp",
    "I(Days^2) + Days",
    "I(Days - 1) + g2",
    "I(Days * 2) + I(Days/2)",
    "factor(Days) + grp",
    "scale(Days) + grp",
    "0 + Days * grp",
    "Days + offset(z)",
    "0 + Intercept + Days * grp"
  )
  for (i in rhs) {
    m <- brms_rhs_fit(i, d_sleep)
    expect_modelmatrix(get_modelmatrix(m), standata_x(m), info = i)
  }
})

test_that("get_modelmatrix - brmsfit, interactions and transformations, new data", {
  skip_if_not_installed("brms")
  skip_if_not_installed("lme4")
  d_sleep <- brms_sleep_data()
  nd <- d_sleep[d_sleep$grp != "c" & d_sleep$Days < 5, ]
  rhs <- c(
    "Days * grp",
    "poly(Days, 2) + grp",
    "scale(Days) + grp",
    "log(Days + 1) + grp"
  )
  for (i in rhs) {
    m <- brms_rhs_fit(i, d_sleep)
    expect_modelmatrix(
      get_modelmatrix(m, data = nd),
      standata_x(m, newdata = nd),
      info = i
    )
  }
})

test_that("get_modelmatrix - brmsfit, function from the environment of the fit", {
  skip_if_not_installed("brms")
  skip_if_not_installed("lme4")
  fit_local <- function(d_fit) {
    half <- function(x) x / 2
    suppressMessages(suppressWarnings(
      brms::brm(Reaction ~ half(Days) + grp, data = d_fit, empty = TRUE)
    ))
  }
  m <- fit_local(brms_sleep_data())
  expect_modelmatrix(get_modelmatrix(m), standata_x(m))
})

test_that("get_modelmatrix - brmsfit, special terms give their variables", {
  skip_if_not_installed("brms")
  skip_if_not_installed("lme4")
  skip_if_not_installed("withr")
  d_sleep <- brms_sleep_data()
  expected <- list(
    "mo(ord) + Days" = c("(Intercept)", "ord.L", "ord.Q", "Days"),
    "me(z, sdx) + Days" = c("(Intercept)", "z", "sdx", "Days"),
    "s(Days) + grp" = c("(Intercept)", "Days", "grpb", "grpc"),
    "gp(Days) + grp" = c("(Intercept)", "Days", "grpb", "grpc"),
    "mo(ord) + Days * grp" = c(
      "(Intercept)",
      "ord.L",
      "ord.Q",
      "Days",
      "grpb",
      "grpc",
      "Days:grpb",
      "Days:grpc"
    ),
    # a variable with the name of a special function is kept as a variable
    "Days * s" = c("(Intercept)", "Days", "s", "Days:s")
  )
  d_sleep$s <- d_sleep$sdx
  for (i in names(expected)) {
    # brm() finds me() only when brms is attached
    m <- withr::with_package("brms", brms_rhs_fit(i, d_sleep))
    expect_identical(colnames(get_modelmatrix(m)), expected[[i]], info = i)
  }
})

test_that("get_modelmatrix - brmsfit, autocorrelation terms have no columns, Issue #1307", {
  skip_if_not_installed("brms")
  skip_if_not_installed("lme4")
  skip_if_not_installed("withr")
  d_sleep <- brms_sleep_data()
  rhs <- c(
    "Days + ar(time = Days, gr = Subject)",
    "Days * grp + arma(time = Days, gr = Subject)",
    "Days + cosy(time = Days, gr = Subject) + z",
    "Days + ar(p = 2)",
    "ma(time = Days, gr = Subject) + Days"
  )
  for (i in rhs) {
    m <- withr::with_package("brms", brms_rhs_fit(i, d_sleep))
    expect_modelmatrix(get_modelmatrix(m), standata_x(m), info = i)
  }
  # a variable with the name of an autocorrelation term is kept
  d_sleep$ar <- d_sleep$z
  m <- withr::with_package("brms", brms_rhs_fit("Days + ar", d_sleep))
  expect_identical(colnames(get_modelmatrix(m)), c("(Intercept)", "Days", "ar"))
})

test_that("get_modelmatrix - brmsfit, position of Intercept, Issue #1307", {
  skip_if_not_installed("brms")
  skip_if_not_installed("lme4")
  d_sleep <- brms_sleep_data()
  rhs <- c(
    "0 + Days + Intercept + z",
    "0 + z + Intercept * Days",
    "0 + Intercept:Days + z",
    "0 + Days:Intercept + grp",
    "0 + Days * grp + Intercept",
    "0 + Intercept"
  )
  for (i in rhs) {
    m <- brms_rhs_fit(i, d_sleep)
    expect_modelmatrix(get_modelmatrix(m), standata_x(m), info = i)
  }
  m <- brms_rhs_fit("0 + Days + Intercept + z", d_sleep)
  expect_identical(colnames(get_modelmatrix(m)), c("Days", "(Intercept)", "z"))
  m <- brms_rhs_fit("0 + z + Intercept * Days", d_sleep)
  expect_identical(
    colnames(get_modelmatrix(m)),
    c("z", "(Intercept)", "Days", "Intercept:Days")
  )
})

test_that("get_modelmatrix - brmsfit, position of Intercept, new data, Issue #1307", {
  skip_if_not_installed("brms")
  skip_if_not_installed("lme4")
  d_sleep <- brms_sleep_data()
  nd <- d_sleep[d_sleep$grp != "c" & d_sleep$Days < 5, ]
  for (i in c("0 + Days + Intercept + z", "0 + Intercept:Days + grp")) {
    m <- brms_rhs_fit(i, d_sleep)
    expect_modelmatrix(
      get_modelmatrix(m, data = nd),
      standata_x(m, newdata = nd),
      info = i
    )
  }
})

test_that("get_modelmatrix - brmsfit, interaction with sum contrasts", {
  skip_if_not_installed("brms")
  d_brms <- mtcars
  d_brms$cyl <- factor(d_brms$cyl)
  contrasts(d_brms$cyl) <- contr.sum(3)
  m <- suppressMessages(suppressWarnings(
    brms::brm(mpg ~ cyl * wt, data = d_brms, empty = TRUE)
  ))
  expect_modelmatrix(get_modelmatrix(m), standata_x(m))
  nd <- droplevels(d_brms[d_brms$cyl != "8", ])
  expect_modelmatrix(get_modelmatrix(m, data = nd), standata_x(m, newdata = nd))
  m <- suppressMessages(suppressWarnings(
    brms::brm(mpg ~ factor(cyl) + wt, data = d_brms, empty = TRUE)
  ))
  expect_no_warning({
    out <- get_modelmatrix(m)
  })
  expect_modelmatrix(out, standata_x(m))
})

# brms names the intercept column "Intercept", insight keeps "(Intercept)"
standata_x_part <- function(model, part, ...) {
  out <- brms::standata(model, ...)[[paste0("X_", part)]]
  colnames(out)[colnames(out) == "Intercept"] <- "(Intercept)"
  out
}

brms_mvnl_data <- function() {
  set.seed(1)
  data.frame(
    y1 = rnorm(40),
    y2 = rnorm(40),
    x = rnorm(40),
    z = rnorm(40),
    f = factor(rep(c("a", "b", "c", "d"), 10)),
    g = factor(rep(1:8, 5))
  )
}

test_that("get_modelmatrix - brmsfit, multivariate models", {
  skip_if_not_installed("brms")
  d_mv <- brms_mvnl_data()
  nd <- d_mv[c(1:3, 38:40), ]
  fits <- list(
    same = suppressMessages(suppressWarnings(brms::brm(
      brms::mvbind(y1, y2) ~ x + f,
      data = d_mv,
      empty = TRUE
    ))),
    different = suppressMessages(suppressWarnings(brms::brm(
      brms::bf(y1 ~ x * f) + brms::bf(y2 ~ poly(z, 2) + (1 | g)) + brms::set_rescor(FALSE),
      data = d_mv,
      empty = TRUE
    )))
  )
  for (i in names(fits)) {
    m <- fits[[i]]
    out <- get_modelmatrix(m)
    expect_named(out, c("y1", "y2"))
    out_nd <- get_modelmatrix(m, data = nd)
    for (resp in names(out)) {
      expect_modelmatrix(out[[resp]], standata_x_part(m, resp), info = paste(i, resp))
      expect_modelmatrix(
        out_nd[[resp]],
        standata_x_part(m, resp, newdata = nd),
        info = paste(i, resp, "new data")
      )
    }
  }
})

test_that("get_modelmatrix - brmsfit, nonlinear models", {
  skip_if_not_installed("brms")
  d_nl <- brms_mvnl_data()
  nd <- d_nl[c(1:3, 38:40), ]
  nl_priors <- c(
    brms::prior(normal(0, 1), nlpar = "a"),
    brms::prior(normal(0, 1), nlpar = "b")
  )
  m <- suppressMessages(suppressWarnings(brms::brm(
    brms::bf(y1 ~ a * exp(b * x), a ~ 1 + z + (1 | g), b ~ 0 + f, nl = TRUE),
    data = d_nl,
    prior = nl_priors,
    empty = TRUE
  )))
  out <- get_modelmatrix(m)
  expect_named(out, c("a", "b"))
  out_nd <- get_modelmatrix(m, data = nd)
  for (nlpar in names(out)) {
    expect_modelmatrix(out[[nlpar]], standata_x_part(m, nlpar), info = nlpar)
    expect_modelmatrix(
      out_nd[[nlpar]],
      standata_x_part(m, nlpar, newdata = nd),
      info = paste(nlpar, "new data")
    )
  }

  # a nonlinear parameter with an intercept only
  m <- suppressMessages(suppressWarnings(brms::brm(
    brms::bf(y1 ~ a + b * x, a ~ 1, b ~ 1 + z, nl = TRUE),
    data = d_nl,
    prior = nl_priors,
    empty = TRUE
  )))
  out <- get_modelmatrix(m, data = nd)
  expect_modelmatrix(out$a, standata_x_part(m, "a", newdata = nd))
  expect_modelmatrix(out$b, standata_x_part(m, "b", newdata = nd))
})

test_that("get_modelmatrix - brmsfit, intercept-only model with new data", {
  skip_if_not_installed("brms")
  d_io <- brms_mvnl_data()
  m <- suppressMessages(suppressWarnings(brms::brm(y1 ~ 1, data = d_io, empty = TRUE)))
  out <- get_modelmatrix(m, data = d_io[1:5, ])
  expect_modelmatrix(out, standata_x(m, newdata = d_io[1:5, ]))
})

test_that("get_modelmatrix - clmm fitted with model = FALSE", {
  skip_if_not_installed("ordinal")
  fx <- clmm_fixture()
  m <- ordinal::clmm(
    rating ~ temp + ch + (1 | judge),
    data = fx$data,
    contrasts = list(temp = "contr.sum"),
    model = FALSE
  )
  expect_modelmatrix(get_modelmatrix(m), get_modelmatrix(fx$model))
})


test_that("get_modelmatrix - lme, new data rows with NA or unknown levels kept", {
  skip_if_not_installed("nlme")
  set.seed(5)
  d_ndrows <- data.frame(
    x = rnorm(120),
    f = factor(sample(c("a", "b", "c"), 120, replace = TRUE)),
    grp = factor(rep(1:12, each = 10))
  )
  d_ndrows$y <- 1 + d_ndrows$x + as.numeric(d_ndrows$f) + rnorm(120)
  m <- nlme::lme(y ~ x + f, random = ~ 1 | grp, data = d_ndrows)
  # rows 2 to 4: NA in `x`, NA in `f`, level "d" not in the model data
  f <- c("a", "b", NA, "d", "c")
  nd <- data.frame(x = c(0.5, NA, 1, -0.2, 0.8), f = f, grp = 1, y = 0)
  # `f` as character vector and as factor with the extra level "d"
  for (f_nd in list(f, factor(f, levels = c("a", "b", "c", "d")))) {
    nd$f <- f_nd
    out <- get_modelmatrix(m, data = nd)
    expect_identical(nrow(out), 5L)
    expect_modelmatrix(
      out[c(1, 5), , drop = FALSE],
      get_modelmatrix(m, data = nd[c(1, 5), ])
    )
    expect_true(all(apply(out[2:4, , drop = FALSE], 1, anyNA)))
  }
})


test_that("get_modelmatrix - brmsfit, ordered predictor given as character in new data", {
  skip_if_not_installed("brms")
  set.seed(6)
  d_ndord <- data.frame(
    x = rnorm(90),
    g = factor(
      sample(c("lo", "mid", "hi"), 90, replace = TRUE),
      levels = c("lo", "mid", "hi"),
      ordered = TRUE
    )
  )
  d_ndord$y <- d_ndord$x + as.numeric(d_ndord$g) + rnorm(90)
  m <- suppressMessages(suppressWarnings(
    brms::brm(y ~ x + g, data = d_ndord, empty = TRUE)
  ))
  nd <- data.frame(x = c(0, 1, 2), g = c("mid", "hi", "lo"), y = 0)
  nd_ordered <- data.frame(g = factor(nd$g, levels = levels(d_ndord$g), ordered = TRUE))
  expected <- stats::model.matrix(~g, nd_ordered)
  out <- get_modelmatrix(m, data = nd)
  expect_modelmatrix(out[, c("g.L", "g.Q")], expected[, c("g.L", "g.Q")])
})


# Arima --------------------------------------------------------------
# ====================================================================

test_that("get_modelmatrix - Arima with xreg", {
  arima_m1 <- stats::arima(LakeHuron, order = c(2, 0, 0), xreg = time(LakeHuron))
  expect_identical(
    get_modelmatrix(arima_m1),
    cbind(intercept = 1, `time(LakeHuron)` = as.numeric(time(LakeHuron)))
  )
})

test_that("get_modelmatrix - Arima, columns follow coef()", {
  # differenced series: arima fits no intercept
  arima_d1 <- stats::arima(LakeHuron, order = c(1, 1, 0), xreg = time(LakeHuron))
  expect_identical(colnames(get_modelmatrix(arima_d1)), "time(LakeHuron)")
  # seasonal MA terms
  arima_seas <- stats::arima(
    USAccDeaths,
    order = c(0, 1, 1),
    seasonal = list(order = c(0, 1, 1)),
    xreg = sin(seq_along(USAccDeaths))
  )
  expect_identical(colnames(get_modelmatrix(arima_seas)), "sin(seq_along(USAccDeaths))")
})

test_that("get_modelmatrix - Arima without xreg", {
  arima_ar1 <- stats::arima(LakeHuron, order = c(1, 0, 0))
  expect_identical(
    get_modelmatrix(arima_ar1),
    matrix(1, nrow = 98, ncol = 1, dimnames = list(NULL, "intercept"))
  )
  # no regression coefficient at all
  arima_ari <- stats::arima(LakeHuron, order = c(1, 1, 0))
  expect_identical(dim(get_modelmatrix(arima_ari)), c(98L, 0L))
})

test_that("get_modelmatrix - Arima, regressors that cannot be used", {
  skip_if(exists("z", envir = globalenv(), inherits = FALSE), "a global `z` exists")
  arima_local_fit <- function() {
    z <- time(LakeHuron)
    stats::arima(LakeHuron, order = c(1, 0, 0), xreg = z)
  }
  arima_local <- arima_local_fit()
  # `z` exists only inside the fitting function
  expect_error(
    get_modelmatrix(arima_local),
    "Could not find the regressors `z`",
    fixed = TRUE
  )

  # a local regressor with the name of a base function (`q()`)
  arima_local_q_fit <- function() {
    q <- time(LakeHuron) # nolint: the test needs the name of a base function
    stats::arima(LakeHuron, order = c(1, 0, 0), xreg = q)
  }
  expect_error(
    get_modelmatrix(arima_local_q_fit()),
    "Could not find the regressors `q`",
    fixed = TRUE
  )

  # a global `z` with another number of rows is not used
  assign("z", 1:3, envir = globalenv())
  withr::defer(rm("z", envir = globalenv()))
  expect_error(
    get_modelmatrix(arima_local),
    "The regressors `z` have 3 rows, but the model has 98 observations",
    fixed = TRUE
  )

  arima_m1 <- stats::arima(LakeHuron, order = c(2, 0, 0), xreg = time(LakeHuron))
  expect_error(
    get_modelmatrix(arima_m1, data = data.frame(x = 1)),
    "New data is not supported for arima models",
    fixed = TRUE
  )
})

test_that("get_modelmatrix - Arima, regressors found by name", {
  # a regressor object that holds NULL means no regressors
  arima_xr_null <- NULL
  arima_null <- stats::arima(LakeHuron, order = c(1, 0, 0), xreg = arima_xr_null)
  expect_identical(colnames(get_modelmatrix(arima_null)), "intercept")

  # a local object of the same name but another size is skipped
  skip_if(
    exists("arima_xr_global", envir = globalenv(), inherits = FALSE),
    "a global `arima_xr_global` exists"
  )
  assign("arima_xr_global", time(LakeHuron), envir = globalenv())
  withr::defer(rm("arima_xr_global", envir = globalenv()))
  arima_global <- stats::arima(LakeHuron, order = c(1, 0, 0), xreg = arima_xr_global)
  arima_wrapper <- function(model) {
    arima_xr_global <- 1:14
    get_modelmatrix(model)
  }
  out <- arima_wrapper(arima_global)
  expect_identical(unname(out[, 2]), as.numeric(time(LakeHuron)))
})

test_that("get_modelmatrix - Arima with stored xreg set by hand, as in forecast::Arima() fits", {
  arima_m1 <- stats::arima(LakeHuron, order = c(2, 0, 0), xreg = time(LakeHuron))
  arima_m1$xreg <- cbind(xreg = 2 * as.numeric(time(LakeHuron)))
  arima_m1$call$xreg <- as.name("arima_no_such_object")
  out <- get_modelmatrix(arima_m1)
  expect_identical(unname(out[, 2]), 2 * as.numeric(time(LakeHuron)))
  expect_identical(colnames(out), c("intercept", "time(LakeHuron)"))

  # stored regressors with more columns than regression coefficients
  arima_m1$xreg <- cbind(a = 1:98, b = 1:98, c = 1:98)
  expect_error(
    get_modelmatrix(arima_m1),
    "The regressors `xreg` have 3 columns, but the model has 2",
    fixed = TRUE
  )
})

test_that("get_modelmatrix pads factors with fewer levels in new data", {
  set.seed(123)
  d <- data.frame(
    y = rnorm(30),
    g = factor(rep(letters[1:3], 10)),
    id = factor(1:30)
  )
  m <- lm(y ~ g + id, data = d)
  nd <- data.frame(y = 1, g = factor("a", levels = letters[1:3]), id = factor("1"))
  expect_silent(get_modelmatrix(m, data = nd))
  mm <- get_modelmatrix(m, data = nd)
  expect_identical(dim(mm), c(1L, length(coef(m))))
  expect_equal(unname(mm[1, ]), c(1, 0, 0, rep(0, 29)), ignore_attr = TRUE)
  # glm() takes the reference level from the factor levels in the data
  m <- glm(y ~ g, data = d)
  mm <- get_modelmatrix(m, data = data.frame(y = 1, g = factor("c")))
  expect_identical(colnames(mm), names(coef(m)))
  expect_equal(unname(mm[1, ]), c(1, 0, 1), ignore_attr = TRUE)
})


# brmsfit from pre-fitted models: interactions and transformed terms, Issue #1307 ----

test_that("get_modelmatrix - brmsfit fixtures, interactions and transformations", {
  skip_on_cran()
  skip_if_not_installed("brms")
  skip_if_offline()
  skip_if_not_installed("httr2")

  m_int <- insight::download_model("brms_4")
  mm <- get_modelmatrix(m_int)
  expect_identical(
    colnames(mm),
    c(
      "(Intercept)", "Sepal.Width", "Speciesversicolor", "Speciesvirginica",
      "Sepal.Width:Speciesversicolor", "Sepal.Width:Speciesvirginica"
    )
  )
  expect_equal(
    unname(mm),
    unname(stats::model.matrix(Sepal.Length ~ Sepal.Width * Species, iris)),
    ignore_attr = TRUE
  )

  m_fct <- insight::download_model("brms_5")
  mm <- get_modelmatrix(m_fct)
  expect_identical(colnames(mm), c("(Intercept)", "factorcyl6", "factorcyl8"))
  expect_equal(
    unname(mm),
    unname(stats::model.matrix(mpg ~ factor(cyl), mtcars)),
    ignore_attr = TRUE
  )
})


# levels and contrasts of the model for new data ----

# data names that no other test file uses
mml_fixture <- function() {
  set.seed(123)
  d_mml <- data.frame(
    f = factor(rep(c("lo", "mid", "hi"), 60), levels = c("lo", "mid", "hi")),
    x = rnorm(180),
    id = factor(rep(1:15, each = 12)),
    w = 1
  )
  d_mml$y <- as.numeric(d_mml$f) + d_mml$x + rnorm(180)
  d_mml$b <- as.integer(d_mml$y > 2)
  d_mml$k <- rpois(180, exp(d_mml$y / 4)) * rep(c(0, 1, 1, 1), 45)
  stats::contrasts(d_mml$f) <- stats::contr.sum(3)
  d_mml
}

expect_mml_matrix <- function(model, ...) {
  nd <- data.frame(
    y = 0,
    b = 0,
    k = 0,
    x = c(0, 1),
    f = c("hi", "lo"),
    stringsAsFactors = FALSE
  )
  # sum contrasts use the code -1 for the last level
  out <- get_modelmatrix(model, data = nd, ...)
  expect_equal(out, cbind(1, c(-1, 1), c(-1, 0), c(0, 1)), ignore_attr = TRUE)
}

test_that("get_modelmatrix - new data, lm and glm", {
  d_mml <- mml_fixture()
  expect_mml_matrix(lm(y ~ f + x, data = d_mml))
  expect_mml_matrix(glm(b ~ f + x, data = d_mml, family = binomial()))
  # with stored design matrix
  expect_mml_matrix(lm(y ~ f + x, data = d_mml, x = TRUE))
  expect_mml_matrix(glm(b ~ f + x, data = d_mml, family = binomial(), x = TRUE))

  # new data need no variables for weights, and poly() keeps its basis
  nd <- data.frame(x = 3:4)
  basis <- cbind(1, predict(poly(d_mml$x, 2), 3:4))
  m <- lm(y ~ poly(x, 2), data = d_mml, weights = w)
  expect_equal(get_modelmatrix(m, data = nd), basis, ignore_attr = TRUE)
  m <- glm(b ~ poly(x, 2), data = d_mml, weights = w, family = binomial())
  expect_equal(get_modelmatrix(m, data = nd), basis, ignore_attr = TRUE)
})

test_that("get_modelmatrix - new data, gam", {
  skip_if_not_installed("mgcv")
  m <- mgcv::gam(y ~ s(x) + f, data = mml_fixture())
  nd <- data.frame(x = c(0, 1), f = c("hi", "lo"), stringsAsFactors = FALSE)
  out <- get_modelmatrix(m, data = nd)
  expect_equal(drop(out %*% coef(m)), predict(m, newdata = nd), ignore_attr = TRUE)
})

test_that("get_modelmatrix - new data, merMod", {
  skip_if_not_installed("lme4")
  d_mml <- mml_fixture()
  expect_mml_matrix(lme4::lmer(y ~ f + x + (1 | id), data = d_mml))
  # levels of factors that are created in the formula
  d_mml$code <- as.integer(d_mml$f)
  m <- lme4::lmer(y ~ factor(code) + x + (1 | id), data = d_mml)
  out <- get_modelmatrix(m, data = data.frame(x = 3:4, code = 3))
  expect_equal(out, cbind(1, 0, 1, 3:4), ignore_attr = TRUE)
})

test_that("get_modelmatrix - new data, glmmTMB", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  d_mml <- mml_fixture()
  m <- glmmTMB::glmmTMB(k ~ x, ziformula = ~ f + x, data = d_mml, family = poisson())
  expect_mml_matrix(m, component = "zi")
  nd <- data.frame(x = 3:4, f = "lo", stringsAsFactors = FALSE)
  expect_equal(get_modelmatrix(m, data = nd), cbind(1, 3:4), ignore_attr = TRUE)
  # component that the model does not have
  expect_identical(ncol(get_modelmatrix(m, data = nd, component = "disp")), 0L)
})

test_that("get_modelmatrix - new data, MixMod", {
  skip_on_cran()
  skip_if_not_installed("GLMMadaptive")
  d_mml <- mml_fixture()
  m <- GLMMadaptive::mixed_model(
    k ~ f + x,
    random = ~ 1 | id,
    data = d_mml,
    family = GLMMadaptive::zi.poisson(),
    zi_fixed = ~x
  )
  # mixed_model() always uses treatment contrasts
  nd <- data.frame(x = 3:4, f = c("hi", "lo"), stringsAsFactors = FALSE)
  expect_equal(get_modelmatrix(m, data = nd), cbind(1, 0, 1:0, 3:4), ignore_attr = TRUE)
  expect_equal(
    get_modelmatrix(m, data = nd, type = "zi_fixed"),
    cbind(1, 3:4),
    ignore_attr = TRUE
  )
})

test_that("get_modelmatrix - new data, zeroinfl and hurdle", {
  skip_if_not_installed("pscl")
  d_mml <- mml_fixture()
  for (fun in list(pscl::zeroinfl, pscl::hurdle)) {
    m <- fun(k ~ f + x | poly(x, 2), data = d_mml)
    expect_mml_matrix(m)
    basis <- cbind(1, predict(poly(d_mml$x, 2), 3:4))
    out <- get_modelmatrix(
      m,
      data = data.frame(x = 3:4, f = "lo", stringsAsFactors = FALSE),
      model = "zero"
    )
    expect_equal(out, basis, ignore_attr = TRUE)
  }
})

test_that("get_modelmatrix - new data, rq", {
  skip_if_not_installed("quantreg")
  d_mml <- mml_fixture()
  expect_mml_matrix(quantreg::rq(y ~ f + x, data = d_mml))
})

test_that("get_modelmatrix - new data, lmrob and glmrob", {
  skip_if_not_installed("robustbase")
  d_mml <- mml_fixture()
  expect_mml_matrix(robustbase::lmrob(y ~ f + x, data = d_mml))
  expect_mml_matrix(robustbase::glmrob(b ~ f + x, data = d_mml, family = binomial()))
  m <- robustbase::lmrob(y ~ poly(x, 2), data = d_mml)
  basis <- cbind(1, predict(poly(d_mml$x, 2), 3:4))
  expect_equal(get_modelmatrix(m, data = data.frame(x = 3:4)), basis, ignore_attr = TRUE)
})

test_that("get_modelmatrix - new data, survey models", {
  skip_if_not_installed("survey")
  d_mml <- mml_fixture()
  d_mml$ordered_y <- cut(d_mml$y, 3)
  d_mml$time <- exp(d_mml$y)
  design <- survey::svydesign(ids = ~1, weights = ~w, data = d_mml)
  expect_mml_matrix(survey::svyglm(y ~ f + x, design = design))
  expect_mml_matrix(survey::svyolr(ordered_y ~ f + x, design = design))
  skip_if_not_installed("survival")
  expect_mml_matrix(survey::svycoxph(survival::Surv(time) ~ f + x, design = design))
  expect_mml_matrix(survey::svysurvreg(survival::Surv(time) ~ f + x, design = design))
})
