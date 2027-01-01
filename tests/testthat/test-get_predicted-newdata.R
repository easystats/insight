skip_on_cran()
skip_if_not_installed("reformulas")

# new data with NA values or unknown factor levels ----

# data names that no other test file uses
pnd_fixture <- function() {
  set.seed(5)
  d_pnd <- data.frame(
    x = rnorm(120),
    f = factor(sample(c("a", "b", "c"), 120, replace = TRUE)),
    grp = factor(rep(1:12, each = 10))
  )
  d_pnd$y <- 1 + d_pnd$x + as.numeric(d_pnd$f) + rnorm(120)
  d_pnd$yo <- cut(d_pnd$y, 4, labels = c("q1", "q2", "q3", "q4"), ordered_result = TRUE)
  d_pnd
}

# 5 rows: rows 1 and 5 complete, row 2 NA in `x`, row 3 NA in `f`,
# row 4 a level of `f` ("d") that the model data does not have
pnd_newdata <- function(d_pnd, character = FALSE) {
  f <- c("a", "b", NA, "d", "c")
  data.frame(
    x = c(0.5, NA, 1, -0.2, 0.8),
    f = if (character) f else factor(f, levels = c("a", "b", "c", "d")),
    grp = factor(c(1, 2, 3, 4, 2), levels = levels(d_pnd$grp)),
    y = 0,
    yo = d_pnd$yo[rep(1, 5)],
    stringsAsFactors = FALSE
  )
}

test_that("get_predicted - lme, new data rows with NA or unknown levels are NA", {
  skip_if_not_installed("nlme")
  d_pnd <- pnd_fixture()
  nd2_pnd <- pnd_newdata(d_pnd)[c(1, 5), ]
  nd2_pnd$f <- factor(nd2_pnd$f, levels = levels(d_pnd$f))
  X <- stats::model.matrix(~ x + f, nd2_pnd)
  m <- nlme::lme(y ~ x + f, random = ~ 1 | grp, data = d_pnd)
  # `f` as factor with the extra level "d", and as character vector
  for (as_character in c(FALSE, TRUE)) {
    nd_pnd <- pnd_newdata(d_pnd, character = as_character)
    warning_messages <- character()
    out <- withCallingHandlers(
      as.data.frame(get_predicted(m, data = nd_pnd, ci = 0.95)),
      warning = function(w) {
        warning_messages <<- c(warning_messages, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    expect_identical(nrow(out), 5L)
    expect_true(all(is.na(out[2:4, c("Predicted", "SE", "CI_low", "CI_high")])))
    expect_equal(
      out$Predicted[c(1, 5)],
      as.vector(stats::predict(m, newdata = nd2_pnd)),
      tolerance = 1e-10
    )
    expect_equal(
      out$SE[c(1, 5)],
      sqrt(diag(X %*% stats::vcov(m) %*% t(X))),
      tolerance = 1e-10,
      ignore_attr = TRUE
    )
    # one warning that names both columns
    expect_length(warning_messages, 1)
    expect_match(warning_messages, "`x`", fixed = TRUE)
    expect_match(warning_messages, "`f`", fixed = TRUE)
  }
})

test_that("get_predicted - lme, new data without the grouping column gives population-level predictions", {
  skip_if_not_installed("nlme")
  d_pnd <- pnd_fixture()
  # `f` keeps the unused extra level "d"
  nd_pnd <- pnd_newdata(d_pnd)[c(1, 5), ]
  nd_pnd$grp <- NULL
  m <- nlme::lme(y ~ x + f, random = ~ 1 | grp, data = d_pnd)
  out <- as.data.frame(get_predicted(m, data = nd_pnd, ci = 0.95))
  expect_equal(
    out$Predicted,
    as.vector(stats::predict(m, newdata = nd_pnd, level = 0)),
    tolerance = 1e-10
  )
})

test_that("get_predicted - clmm, no fitted values of the model data for new data", {
  skip_if_not_installed("ordinal")
  d_pnd <- pnd_fixture()
  nd_pnd <- pnd_newdata(d_pnd)[c(1, 5), ]
  m <- ordinal::clmm(yo ~ x + f + (1 | grp), data = d_pnd)
  expect_warning(
    get_predicted(m, data = nd_pnd),
    "Could not compute predictions for model of class `clmm`.",
    fixed = TRUE
  )
  expect_null(suppressWarnings(get_predicted(m, data = nd_pnd)))
  expect_warning(
    get_predicted(m, newdata = nd_pnd),
    "Could not compute predictions for model of class `clmm`.",
    fixed = TRUE
  )
  expect_null(suppressWarnings(get_predicted(m, newdata = nd_pnd)))
})

test_that("get_predicted - gnls, new data gives predictions", {
  skip_if_not_installed("nlme")
  d_pnd_soy <- nlme::Soybean
  m <- nlme::gnls(weight ~ SSlogis(Time, Asym, xmid, scal), data = d_pnd_soy)
  # only the warning about standard errors is muffled
  muffle_se_warning <- function(w) {
    if (grepl("standard errors", conditionMessage(w), fixed = TRUE)) {
      invokeRestart("muffleWarning")
    }
  }
  expected <- as.vector(stats::predict(m, newdata = d_pnd_soy[1:3, ]))
  out <- withCallingHandlers(
    get_predicted(m, data = d_pnd_soy[1:3, ]),
    warning = muffle_se_warning
  )
  expect_equal(as.vector(out), expected, tolerance = 1e-10)
  out <- withCallingHandlers(
    get_predicted(m, newdata = d_pnd_soy[1:3, ]),
    warning = muffle_se_warning
  )
  expect_equal(as.vector(out), expected, tolerance = 1e-10)
})

test_that("get_predicted - lme, no row can be predicted", {
  skip_if_not_installed("nlme")
  d_pnd <- pnd_fixture()
  nd_pnd <- pnd_newdata(d_pnd)[2:4, ]
  m <- nlme::lme(y ~ x + f, random = ~ 1 | grp, data = d_pnd)
  expect_warning(
    get_predicted(m, data = nd_pnd),
    "Could not compute predictions for 3 row(s)",
    fixed = TRUE
  )
  expect_null(suppressWarnings(get_predicted(m, data = nd_pnd)))
})

test_that("get_predicted - lme, `ci_type` does not drop the intervals", {
  skip_if_not_installed("nlme")
  d_pnd <- pnd_fixture()
  nd_pnd <- pnd_newdata(d_pnd)[c(1, 5), ]
  m <- nlme::lme(y ~ x + f, random = ~ 1 | grp, data = d_pnd)
  out <- as.data.frame(get_predicted(m, data = nd_pnd, ci = 0.95, ci_type = "confidence"))
  expect_false(anyNA(out[c("SE", "CI_low", "CI_high")]))
  expect_equal(
    out,
    as.data.frame(get_predicted(m, data = nd_pnd, ci = 0.95)),
    tolerance = 1e-10
  )
})

test_that("get_predicted - lme, intervals use the smallest df, also without new data", {
  skip_if_not_installed("nlme")
  # `Sex` is constant within `Subject`, so its df differ from those of `age`
  d_pnd_orth <- nlme::Orthodont
  m <- nlme::lme(distance ~ age + Sex, random = ~ 1 | Subject, data = d_pnd_orth)
  dof <- min(get_df(m, type = "wald"))
  out <- as.data.frame(get_predicted(m, ci = 0.95))
  expect_equal(
    out$CI_high - out$CI_low,
    2 * stats::qt(0.975, dof) * out$SE,
    tolerance = 1e-10
  )
})

test_that("get_predicted - clmm, fitted values only for data that matches the model data", {
  skip_if_not_installed("ordinal")
  d_pnd <- pnd_fixture()
  m <- ordinal::clmm(yo ~ x + f + (1 | grp), data = d_pnd)
  # The model data, given explicitly, still gets the fitted values. The variance
  # of the random intercepts is estimated as 0, so it depends on the platform
  # whether the variance-covariance matrix exists. If it exists, there is another
  # warning, because the standard errors cannot be computed.
  expect_no_warning(
    {
      out <- get_predicted(m, data = d_pnd)
    },
    message = "Could not compute predictions"
  )
  expect_equal(as.vector(out), as.vector(get_predicted(m)), tolerance = 1e-10)
  # reordered rows of the model data, and only some of its predictor columns,
  # do not
  skip_on_os("linux")
  for (nd_pnd in list(d_pnd[rev(seq_len(nrow(d_pnd))), ], d_pnd["grp"])) {
    expect_warning(
      get_predicted(m, data = nd_pnd),
      "Could not compute predictions for model of class `clmm`.",
      fixed = TRUE
    )
    expect_null(suppressWarnings(get_predicted(m, data = nd_pnd)))
  }
})

test_that("get_predicted - lme, an explicit `level` is used", {
  skip_if_not_installed("nlme")
  d_pnd <- pnd_fixture()
  nd_pnd <- pnd_newdata(d_pnd)[c(1, 5), ]
  m <- nlme::lme(y ~ x + f, random = ~ 1 | grp, data = d_pnd)
  out <- get_predicted(m, data = nd_pnd, level = 0)
  expect_equal(
    as.vector(out),
    as.vector(stats::predict(m, newdata = nd_pnd, level = 0)),
    tolerance = 1e-10
  )
})

test_that("get_predicted - lme, `ci` sets the interval level", {
  skip_if_not_installed("nlme")
  d_pnd <- pnd_fixture()
  nd_pnd <- pnd_newdata(d_pnd)[c(1, 5), ]
  m <- nlme::lme(y ~ x + f, random = ~ 1 | grp, data = d_pnd)
  dof <- min(get_df(m, type = "wald"))
  for (new_data in list(nd_pnd, NULL)) {
    out <- as.data.frame(get_predicted(m, data = new_data, ci = 0.5))
    expect_equal(
      out$CI_high - out$Predicted,
      stats::qt(0.75, dof) * out$SE,
      tolerance = 1e-10
    )
    # no intervals without `ci`
    out <- as.data.frame(get_predicted(m, data = new_data))
    expect_false(any(c("CI_low", "CI_high") %in% colnames(out)))
  }
})


# zero-inflated models ----

zipnd_fixture <- function() {
  set.seed(11)
  d <- data.frame(
    x = rnorm(200),
    grp = factor(rep(1:20, each = 10))
  )
  mu <- exp(0.5 + 0.4 * d$x + rnorm(20, sd = 0.3)[d$grp])
  zero <- stats::rbinom(200, 1, stats::plogis(-1 + 0.5 * d$x))
  d$count <- stats::rpois(200, mu) * (1 - zero)
  d
}

test_that("get_predicted - zero-inflated glmmTMB, data object overwritten after the fit", {
  skip_if_not_installed("glmmTMB")
  d_zipnd <- zipnd_fixture()
  d_copy <- d_zipnd
  m_fe <- glmmTMB::glmmTMB(
    count ~ x,
    ziformula = ~x,
    family = poisson(),
    data = d_zipnd
  )
  expected_fe <- stats::predict(m_fe, newdata = d_copy, type = "response")
  d_zipnd <- NULL

  out <- get_predicted(m_fe, predict = "expectation")
  expect_equal(as.numeric(out), as.numeric(expected_fe), tolerance = 1e-6)

  # the intervals use the recovered data
  set.seed(7)
  out <- as.data.frame(get_predicted(m_fe, predict = "expectation", ci = 0.95))
  set.seed(7)
  expected <- as.data.frame(get_predicted(
    m_fe,
    data = d_copy,
    predict = "expectation",
    ci = 0.95
  ))
  expect_equal(out, expected, tolerance = 1e-10)
})

test_that("get_predicted - zero-inflated glmmTMB and zeroinfl, `newdata` gives the same as `data`", {
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("pscl")
  d_zipnd2 <- zipnd_fixture()
  nd_zipnd2 <- d_zipnd2[c(3, 50, 120, 199), ]
  models <- list(
    glmmTMB = glmmTMB::glmmTMB(
      count ~ x + (1 | grp),
      ziformula = ~x,
      family = poisson(),
      data = d_zipnd2
    ),
    zeroinfl = pscl::zeroinfl(count ~ x | x, data = d_zipnd2, dist = "poisson")
  )
  for (m in models) {
    set.seed(3)
    with_data <- as.data.frame(get_predicted(m, data = nd_zipnd2, ci = 0.95))
    set.seed(3)
    with_newdata <- as.data.frame(get_predicted(m, newdata = nd_zipnd2, ci = 0.95))
    expect_equal(with_newdata, with_data, tolerance = 1e-10)
  }
  # bootstrapped predictions
  set.seed(3)
  with_data <- get_predicted(models$glmmTMB, data = nd_zipnd2, iterations = 5)
  set.seed(3)
  with_newdata <- get_predicted(models$glmmTMB, newdata = nd_zipnd2, iterations = 5)
  expect_equal(with_newdata, with_data, tolerance = 1e-10, ignore_attr = TRUE)
})


# factors with other levels or types than in the model data ----

# compares standard errors on the link scale with sqrt(diag(X V X'))
expect_pnd_se <- function(model, V = stats::vcov(model)) {
  # rows for the levels "c" and "a" of a factor with sum contrasts
  X <- cbind(1, c(0.5, 1), c(-1, 1), c(-1, 0))
  expected <- sqrt(diag(X %*% as.matrix(V)[1:4, 1:4] %*% t(X)))
  for (f in list(
    c("c", "a"),
    factor(c("c", "a")),
    factor(c("c", "a"), levels = c("c", "b", "a"))
  )) {
    out <- get_predicted(
      model,
      data = data.frame(x = c(0.5, 1), f = f),
      predict = "link",
      ci = 0.95,
      include_random = FALSE
    )
    expect_equal(as.data.frame(out)$SE, expected, tolerance = 1e-4, ignore_attr = TRUE)
  }
}

pnd_fixture_sum <- function() {
  d_pnd <- pnd_fixture()
  stats::contrasts(d_pnd$f) <- stats::contr.sum(3)
  d_pnd$b <- as.integer(d_pnd$y > 3)
  d_pnd$k <- rpois(120, exp(d_pnd$y / 4)) * rep(c(0, 1, 1, 1), 30)
  d_pnd
}

test_that("get_predicted - standard errors for any type of factor in new data", {
  d_pnd <- pnd_fixture_sum()
  expect_pnd_se(lm(y ~ x + f, data = d_pnd))
  expect_pnd_se(lm(y ~ x + f, data = d_pnd, x = TRUE))
  expect_pnd_se(glm(b ~ x + f, data = d_pnd, family = binomial()))

  skip_if_not_installed("lme4")
  expect_pnd_se(lme4::lmer(y ~ x + f + (1 | grp), data = d_pnd))

  skip_if_not_installed("quantreg")
  m <- quantreg::rq(y ~ x + f, data = d_pnd)
  expect_pnd_se(m, V = get_varcov(m))

  skip_if_not_installed("robustbase")
  expect_pnd_se(robustbase::lmrob(y ~ x + f, data = d_pnd))
  expect_pnd_se(robustbase::glmrob(b ~ x + f, data = d_pnd, family = binomial()))
})

test_that("get_predicted - standard errors, special cases of new data", {
  d_pnd <- pnd_fixture_sum()
  se <- function(model, nd, ...) {
    as.data.frame(get_predicted(model, data = nd, ci = 0.95, ...))$SE
  }

  # variables for weights are not in the new data, basis of poly()
  nd <- data.frame(x = c(0.5, 1), f = c("c", "a"), stringsAsFactors = FALSE)
  d_pnd$w <- rep(1:2, 60)
  m <- glm(b ~ poly(x, 2) + f, data = d_pnd, weights = w, family = quasibinomial())
  expected <- predict(m, newdata = nd, se.fit = TRUE)$se.fit
  expect_equal(
    se(m, nd, predict = "link"),
    expected,
    tolerance = 1e-4,
    ignore_attr = TRUE
  )

  # one row, more coefficients in the design matrix than in the covariance matrix
  d_pnd$f2 <- d_pnd$f
  m <- lm(y ~ f + f2, data = d_pnd)
  nd <- data.frame(f = "a", f2 = "a", stringsAsFactors = FALSE)
  expected <- suppressWarnings(predict(m, newdata = nd, se.fit = TRUE)$se.fit)
  out <- suppressWarnings(se(m, nd, verbose = FALSE))
  expect_equal(out, expected, tolerance = 1e-4, ignore_attr = TRUE)

  # covariance matrix of another model
  m <- lm(y ~ x, data = d_pnd)
  expect_warning(se(m, data.frame(x = 1), vcov = diag(3)), "non-conformable")

  skip_if_not_installed("geepack")
  m <- geepack::geeglm(y ~ x + f, id = grp, data = d_pnd[order(d_pnd$grp), ])
  nd <- data.frame(x = c(0.5, 1), f = c("c", "a"), stringsAsFactors = FALSE)
  variance <- se(m, nd, predict = "link", verbose = FALSE)^2 + get_sigma(m)^2
  out <- se(m, nd, predict = "prediction", verbose = FALSE)
  expect_equal(out, sqrt(variance), tolerance = 1e-4, ignore_attr = TRUE)
})

test_that("get_predicted - svyglm with missing values in new data", {
  skip_if_not_installed("survey")
  d_pnd <- pnd_fixture_sum()
  d_pnd$w <- 1
  design <- survey::svydesign(ids = ~1, weights = ~w, data = d_pnd)
  m <- survey::svyglm(y ~ x + f, design = design)
  nd <- data.frame(x = c(0.5, NA, 1), f = c("c", "b", "a"), stringsAsFactors = FALSE)
  out <- as.data.frame(get_predicted(m, data = nd, ci = 0.95))
  expected <- predict(m, newdata = nd[-2, ])
  expect_equal(out$Predicted, as.vector(expected), tolerance = 1e-4)
  expect_equal(out$SE, survey::SE(expected), tolerance = 1e-4, ignore_attr = TRUE)

  # missing values are a level of the factor
  d_pnd$f[1:10] <- NA
  d_pnd$f <- addNA(d_pnd$f)
  design <- survey::svydesign(ids = ~1, weights = ~w, data = d_pnd)
  m <- survey::svyglm(y ~ x + f, design = design)
  nd <- data.frame(x = c(0.5, 1, 1), f = c("c", NA, "a"), stringsAsFactors = FALSE)
  out <- as.data.frame(get_predicted(m, data = nd, ci = 0.95))
  expected <- predict(m, newdata = nd)
  expect_equal(out$Predicted, as.vector(expected), tolerance = 1e-4)
  expect_equal(out$SE, survey::SE(expected), tolerance = 1e-4, ignore_attr = TRUE)
})

test_that("get_predicted - intervals of zero-inflated models for any type of factor in new data", {
  skip_on_cran()
  skip_if_not_installed("pscl")
  d_pnd <- pnd_fixture_sum()
  predict_zi <- function(model, f) {
    set.seed(1)
    out <- get_predicted(
      model,
      data = data.frame(x = 1, f = f),
      ci = 0.95,
      include_random = FALSE,
      iterations = 4000
    )
    as.data.frame(out)[c("Predicted", "SE", "CI_low", "CI_high")]
  }
  d_treatment <- d_pnd
  stats::contrasts(d_treatment$f) <- stats::contr.treatment(3)
  all_levels <- factor(c("c", "a"), levels = c("a", "b", "c"))
  for (fun in list(pscl::zeroinfl, pscl::hurdle)) {
    m <- fun(k ~ poly(x, 2) + f | f, data = d_pnd)
    expected <- predict_zi(m, all_levels)
    expect_equal(predict_zi(m, c("c", "a")), expected, tolerance = 1e-6)
    # the same model with other contrasts and without poly()
    m <- fun(k ~ x + I(x^2) + f | f, data = d_treatment)
    expect_equal(predict_zi(m, all_levels), expected, tolerance = 0.05)
  }

  # models without model frame
  m <- pscl::zeroinfl(k ~ x + f | f, data = d_pnd)
  expected <- predict_zi(m, all_levels)
  m <- pscl::zeroinfl(k ~ x + f | f, data = d_pnd, model = FALSE)
  expect_equal(predict_zi(m, c("c", "a")), expected, tolerance = 1e-6)
})

test_that("get_predicted - svyglm predictions use the basis and offset of the model", {
  skip_if_not_installed("survey")
  set.seed(1)
  d <- data.frame(
    x = rnorm(100),
    f = factor(sample(c("a", "b", "c"), 100, TRUE)),
    o = runif(100),
    w = runif(100, 1, 3)
  )
  d$y <- d$x^2 + rnorm(100)
  d$b <- rbinom(100, 1, plogis(d$x))
  design <- survey::svydesign(ids = ~1, weights = ~w, data = d)
  nd <- data.frame(x = c(0.1, 1, 2), f = c("a", "b", "c"), o = c(0, 0.5, 1), stringsAsFactors = FALSE)

  # reference: X %*% coef from the terms of the model, which have "predvars"
  eta <- function(m, data, offset = 0) {
    X <- model.matrix(delete.response(terms(m)), data, xlev = list(f = levels(d$f)))
    as.vector(X %*% coef(m)) + offset
  }

  formulas <- list(
    y ~ f + poly(x, 2),
    y ~ f + splines::ns(x, 3),
    y ~ f + scale(x),
    y ~ f + x + offset(2 * o)
  )
  for (i in formulas) {
    m <- survey::svyglm(i, design = design)
    off <- if (any(all.vars(i) == "o")) 2 * nd$o else rep(0, 3)
    for (rows in list(1, 1:3)) {
      out <- as.data.frame(get_predicted(m, data = nd[rows, ], ci = 0.95))
      expect_equal(out$Predicted, eta(m, nd[rows, ], off[rows]), tolerance = 1e-6)
      expect_equal((out$CI_low + out$CI_high) / 2, out$Predicted, tolerance = 1e-6)
    }
    # original rows, with the SE from survey
    out <- as.data.frame(get_predicted(m, ci = 0.95))
    expect_equal(out$Predicted, unname(fitted(m)), tolerance = 1e-6)
    V <- model.matrix(m)
    expect_equal(out$SE, sqrt(rowSums((V %*% vcov(m)) * V)), tolerance = 1e-6, ignore_attr = TRUE)

    m <- survey::svyglm(update(i, b ~ .), design = design, family = quasibinomial())
    for (rows in list(1, 1:3)) {
      out <- as.vector(get_predicted(m, data = nd[rows, ]))
      expect_equal(out, plogis(eta(m, nd[rows, ], off[rows])), tolerance = 1e-6)
    }
    expect_equal(as.vector(get_predicted(m)), unname(fitted(m)), tolerance = 1e-6)
  }

  # `offset` argument
  m <- survey::svyglm(y ~ x, design = design, offset = o)
  X <- cbind(1, nd$x)
  expect_equal(as.vector(get_predicted(m, data = nd)), as.vector(X %*% coef(m)) + nd$o, tolerance = 1e-6)
  expect_equal(as.vector(get_predicted(m)), unname(fitted(m)), tolerance = 1e-6)
})
