skip_if_not_installed("glmmTMB")
skip_if_not_installed("lme4")
skip_if_not_installed("TMB")

test_that("null_model with offset-1", {
  data(mtcars)
  m1 <- suppressWarnings(lme4::glmer.nb(
    mpg ~ disp + (1 | cyl) + offset(log(wt)),
    data = mtcars
  ))
  m2 <- suppressWarnings(lme4::glmer.nb(
    mpg ~ disp + (1 | cyl),
    offset = log(wt),
    data = mtcars
  ))
  nm1 <- null_model(m1)
  nm2 <- null_model(m2)
  expect_equal(glmmTMB::fixef(nm1), glmmTMB::fixef(nm2), tolerance = 1e-4)
})

test_that("null_model() returns models that are already a null model", {
  data(mtcars)
  m <- lm(mpg ~ 1, data = mtcars)
  expect_identical(null_model(m), m)
  m <- glm(carb ~ 1, data = mtcars, family = poisson(), offset = log(wt))
  expect_identical(null_model(m), m)
  # the null model has an intercept
  expect_named(coef(null_model(lm(mpg ~ 0 + wt, data = mtcars))), "(Intercept)")

  skip_if_not_installed("lme4")
  data(sleepstudy, package = "lme4")
  m <- lme4::lmer(Reaction ~ 1 + (Days | Subject), data = sleepstudy)
  expect_identical(null_model(m), m)
  m <- lme4::lmer(Reaction ~ 0 + (1 | Subject), data = sleepstudy)
  expect_named(lme4::fixef(null_model(m)), "(Intercept)")

  skip_if_not_installed("glmmTMB")
  data(Salamanders, package = "glmmTMB")
  m <- glmmTMB::glmmTMB(
    count ~ 1 + (1 | site),
    ziformula = ~1,
    data = Salamanders,
    family = poisson()
  )
  expect_identical(null_model(m), m)
  # the zero-inflation component has a predictor
  m2 <- glmmTMB::glmmTMB(
    count ~ 1 + (1 | site),
    ziformula = ~mined,
    data = Salamanders,
    family = poisson()
  )
  expect_equal(
    as.numeric(logLik(null_model(m2))),
    as.numeric(logLik(m)),
    tolerance = 1e-4
  )
})

test_that("null_model finds objects local to the function that fitted the model", {
  data(Salamanders, package = "glmmTMB")
  d <- Salamanders[Salamanders$spp == "GP", ]
  fit_glm <- function(df) {
    fam <- poisson()
    stats::glm(count ~ mined, data = df, family = fam)
  }
  fit_glmer <- function(df) {
    fam <- poisson()
    lme4::glmer(count ~ mined + (1 | site), data = df, family = fam)
  }
  nm_glm <- null_model(fit_glm(d))
  expect_equal(
    stats::coef(nm_glm),
    stats::coef(stats::glm(count ~ 1, data = d, family = poisson())),
    tolerance = 1e-6
  )
  nm_glmer <- null_model(fit_glmer(d))
  expect_equal(
    lme4::fixef(nm_glmer),
    lme4::fixef(lme4::glmer(count ~ 1 + (1 | site), data = d, family = poisson())),
    tolerance = 1e-4
  )
})

skip_on_os("mac") # error: FreeADFunObject

test_that("null_model finds objects local to the function that fitted a glmmTMB model", {
  data(Salamanders, package = "glmmTMB")
  d <- Salamanders[Salamanders$spp == "GP", ]
  fit_zi <- function(df) {
    fam <- "poisson"
    glmmTMB::glmmTMB(
      count ~ mined + (1 | site),
      ziformula = ~mined,
      data = df,
      family = fam
    )
  }
  nm_zi <- null_model(fit_zi(d))
  expect_equal(
    glmmTMB::fixef(nm_zi)$zi,
    glmmTMB::fixef(glmmTMB::glmmTMB(
      count ~ 1 + (1 | site),
      ziformula = ~1,
      data = d,
      family = "poisson"
    ))$zi,
    tolerance = 1e-4
  )
})

test_that("null_model with offset-2", {
  data(mtcars)
  m1 <- suppressWarnings(glmmTMB::glmmTMB(
    mpg ~ disp + (1 | cyl) + offset(log(wt)),
    data = mtcars
  ))
  m2 <- suppressWarnings(glmmTMB::glmmTMB(
    mpg ~ disp + (1 | cyl),
    offset = log(wt),
    data = mtcars
  ))
  nm1 <- null_model(m1)
  nm2 <- null_model(m2)
  expect_equal(glmmTMB::fixef(nm1), glmmTMB::fixef(nm2), tolerance = 1e-4)
})

test_that("null_model zero-inflated", {
  data(fish, package = "insight")
  m0 <- glmmTMB::glmmTMB(
    count ~ (1 | persons),
    ziformula = ~ (1 | persons),
    offset = log(ID),
    data = fish,
    family = poisson()
  )
  m1 <- glmmTMB::glmmTMB(
    count ~ child + camper + (1 | persons),
    ziformula = ~ child + camper + (1 | persons),
    offset = log(ID),
    data = fish,
    family = poisson()
  )
  out <- null_model(m1)
  expect_equal(glmmTMB::fixef(out), glmmTMB::fixef(m0), tolerance = 1e-4)

  m0 <- glmmTMB::glmmTMB(
    count ~ (1 | persons),
    ziformula = ~1,
    offset = log(ID),
    data = fish,
    family = poisson()
  )
  m1 <- glmmTMB::glmmTMB(
    count ~ child + camper + (1 | persons),
    ziformula = ~ child + camper,
    offset = log(ID),
    data = fish,
    family = poisson()
  )
  out <- null_model(m1)
  expect_equal(glmmTMB::fixef(out), glmmTMB::fixef(m0), tolerance = 1e-4)
})


test_that("null_model warns for badly formulated response", {
  data(iris)
  model <- lm(iris[, 2] ~ Species, data = iris)
  expect_warning(null_model(model), regex = "Using indexed")
})


test_that("null_model, multinom, correct base-model with NA", {
  skip_on_cran()
  skip_if_not_installed("nnet")

  n_obs <- 1000
  softmax <- function(x) {
    exp(x - max(x)) / sum(exp(x - max(x)))
  }
  sample_y <- function(x) {
    sample(1:3, size = 1, prob = softmax(c(0.25 * x, -0.1 * x, 0 * x)))
  }
  set.seed(123)
  sim_df <- data.frame(x = rnorm(n_obs, 0, 1), y = NA)

  for (i in 1:nrow(sim_df)) {
    sim_df$y[i] <- sample_y(sim_df$x[i])
  }

  sim_df$x[1:500] <- NA
  sim_df2 <- sim_df[!is.na(sim_df$x), ]

  m1 <- nnet::multinom(y ~ x, data = sim_df, trace = FALSE)
  m2 <- nnet::multinom(y ~ x, data = sim_df2, trace = FALSE)

  out1 <- get_loglikelihood(null_model(m1))
  out2 <- get_loglikelihood(null_model(m1))
  expect_equal(out1, out2, tolerance = 1e-4, ignore_attr = TRUE)
})


test_that("null_model with non-mixed glmmTMB", {
  skip_if_not_installed("glmmTMB")
  set.seed(101)
  dd <- data.frame(x = rnorm(200))
  dd$y <- glmmTMB::simulate_new(
    ~ 1 + x,
    newdata = dd,
    newparams = list(beta = c(0, 1), betadisp = -1),
    weights = rep(10, nrow(dd)),
    family = glmmTMB::betabinomial()
  )[[1]]
  dd$success <- round(runif(nrow(dd), 0, dd$y))
  d <<- dd

  m <- glmmTMB::glmmTMB(
    y / 10 ~ 1 + x,
    data = d,
    weights = rep(10, nrow(d)),
    family = glmmTMB::betabinomial()
  )
  out <- get_loglikelihood(null_model(m))
  expect_equal(as.numeric(out), -328.5402, tolerance = 1e-4, ignore_attr = TRUE)
})


test_that("null_model with offset-3", {
  set.seed(123)
  N <- 100 # Samples
  x <- runif(N, 0, 10) # Predictor
  off <- rgamma(N, 3, 2) # Offset variable
  yhat <- -1 + x * 0.5 + log(off) # Prediction on log scale

  y <- rpois(N, exp(yhat)) # Poisson process
  y <- ifelse(rbinom(N, 1, 0.3), 0, y) # Zero-inflation process

  d <<- data.frame(y = y, x, logOff = log(off)) # Storage dataframe

  m1 <- glm(y ~ x + offset(logOff), data = d, family = "poisson")
  m2 <- glm(y ~ x, offset = logOff, data = d, family = "poisson")
  m3 <- glm(y ~ offset(logOff) + x, data = d, family = "poisson")
  nm1 <- null_model(m1)
  nm2 <- null_model(m2)
  nm3 <- null_model(m3)
  expect_equal(coef(nm1), coef(nm2), tolerance = 1e-4)
  expect_equal(coef(nm1), coef(nm3), tolerance = 1e-4)
})


test_that("null_model with nested-parenthesis offset and trailing terms", {
  # `.grep_offset_term()` used to extract the offset with a paren-blind regex,
  # which broke when the offset expression itself contained parentheses
  # (`offset(log(x))`) AND a term that *itself* contains parentheses followed
  # the offset in the formula (`... + offset(log(x)) + factor(g)`): the offset's
  # closing paren was then no longer the last `)` in the deparsed formula, so an
  # unbalanced, unparseable string was captured and null_model() errored.
  # NOTE: the trailing term must contain parens, otherwise the offset's `)` is
  # still the last one in the string and the old regex happened to work.
  set.seed(123)
  N <- 200
  x <- runif(N, 0, 10)
  g <- factor(sample(letters[1:3], N, replace = TRUE))
  off <- rgamma(N, 3, 2)
  y <- rpois(N, exp(-1 + 0.5 * x + log(off)))
  d <<- data.frame(y = y, x = x, g = g, off = off)

  # inline offset (nested paren) with a parenthesised term AFTER it
  m1 <- glm(y ~ x + offset(log(off)) + factor(g), data = d, family = "poisson")
  # equivalent model with the offset supplied via the `offset` argument
  m2 <- glm(y ~ x + factor(g), offset = log(off), data = d, family = "poisson")

  nm1 <- null_model(m1)
  nm2 <- null_model(m2)
  # the null model builds without error and keeps the offset
  expect_identical(find_offset(nm1), "off")
  expect_equal(coef(nm1), coef(nm2), tolerance = 1e-4)
})


test_that("null_model with nested-parenthesis offset, glmmTMB", {
  # same shape as the test above, but for glmmTMB - the class the issue was
  # originally reported for. The conditional formula deparses to
  # `mpg ~ disp + offset(log(wt)) + factor(gear)`, so the offset's closing
  # paren is not the last `)` in the string.
  data(mtcars)
  m1 <- suppressWarnings(glmmTMB::glmmTMB(
    mpg ~ disp + offset(log(wt)) + factor(gear) + (1 | cyl),
    data = mtcars
  ))
  m2 <- suppressWarnings(glmmTMB::glmmTMB(
    mpg ~ disp + factor(gear) + (1 | cyl),
    offset = log(wt),
    data = mtcars
  ))
  nm1 <- null_model(m1)
  nm2 <- null_model(m2)
  expect_identical(find_offset(nm1), "wt")
  expect_equal(glmmTMB::fixef(nm1), glmmTMB::fixef(nm2), tolerance = 1e-4)
})


test_that("null_model, DirichletRegModel", {
  skip_if_not_installed("DirichletReg")
  data(ArcticLake, package = "DirichletReg")
  ArcticLake$Y <- suppressWarnings(DirichletReg::DR_data(ArcticLake[, 1:3]))
  m_common <- DirichletReg::DirichReg(Y ~ depth, ArcticLake, model = "common")
  m_alt <- DirichletReg::DirichReg(Y ~ depth | depth, ArcticLake, model = "alternative")

  # intercept-only mean model for all components
  null_common <- DirichletReg::DirichReg(Y ~ 1, ArcticLake, model = "common")
  expect_equal(
    as.numeric(get_loglikelihood(null_model(m_common))),
    as.numeric(logLik(null_common)),
    tolerance = 1e-4
  )

  # the precision model is kept
  null_alt <- DirichletReg::DirichReg(Y ~ 1 | depth, ArcticLake, model = "alternative")
  nm_alt <- null_model(m_alt)
  expect_identical(nm_alt$parametrization, "alternative")
  expect_equal(
    as.numeric(get_loglikelihood(nm_alt)),
    as.numeric(logLik(null_alt)),
    tolerance = 1e-4
  )
})


skip_if_not_installed("MASS")
skip_if_not_installed("withr")
withr::with_options(
  list(contrasts = c("contr.treatment", "contr.poly")),
  test_that("null_model, works with weights", {
    data(housing, package = "MASS")
    model <- MASS::polr(Sat ~ Infl + Type + Cont, weights = Freq, data = housing)
    out <- get_loglikelihood(null_model(model))
    expect_equal(as.numeric(out), -1824.4388132921, tolerance = 1e-4, ignore_attr = TRUE)
  })
)
