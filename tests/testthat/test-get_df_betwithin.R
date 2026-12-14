skip_on_cran()
skip_if_not_installed("lme4")
skip_if_not_installed("nlme")

# Reference: SAS/STAT PROC MIXED, repeated measures example with the
# Potthoff and Roy (1964) growth data (nlme::Orthodont), model
# `y = Gender Age Gender*Age`, `repeated / type=cs subject=Person`, default
# DDFM=BETWITHIN. "Type 3 Tests of Fixed Effects": Gender den DF 25, Age 79,
# Age*Gender 79.
# https://support.sas.com/documentation/cdl/en/statug/63962/HTML/default/statug_mixed_sect034.htm
test_that("get_df(type = 'betwithin') matches SAS PROC MIXED", {
  d <- as.data.frame(nlme::Orthodont)
  d$Subject <- factor(as.character(d$Subject))
  m <- lme4::lmer(distance ~ Sex * age + (1 | Subject), data = d, REML = FALSE)
  out <- get_df(m, type = "betwithin")
  expect_equal(out[["SexFemale"]], 25, ignore_attr = TRUE)
  expect_equal(out[["age"]], 79, ignore_attr = TRUE)
  expect_equal(out[["SexFemale:age"]], 79, ignore_attr = TRUE)
  m2 <- nlme::lme(distance ~ Sex * age, random = ~ 1 | Subject, data = d, method = "ML")
  expect_equal(out[-1], m2$fixDF$X[-1], ignore_attr = TRUE)
})

test_that("get_df(type = 'betwithin') for factor random slopes", {
  set.seed(1)
  d <- expand.grid(id = factor(1:20), f = factor(c("a", "b", "c")), rep = 1:3)
  d$x <- rnorm(nrow(d))
  d$y <- rnorm(nrow(d)) + as.integer(d$f) * 0.3
  m <- suppressMessages(lme4::lmer(y ~ f + x + (1 + f | id), data = d))
  out <- get_df(m, type = "betwithin")
  expect_equal(out, c(`(Intercept)` = 19, fb = 157, fc = 157, x = 157), tolerance = 1e-8)
})
