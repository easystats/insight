test_that("n_obs(disaggregate = TRUE) for responses computed in the formula", {
  d <- mtcars
  d$k <- d$carb
  d$size <- 8
  d$fail <- 8 - d$k
  # the number of trials is 8 in each of the 32 rows
  models <- list(
    glm(cbind(k, fail) ~ wt, family = binomial, data = d),
    glm(cbind(k, size - k) ~ wt, family = binomial, data = d),
    glm(cbind(k, 8 - k) ~ wt, family = binomial, data = d),
    glm(k / size ~ wt, family = binomial, data = d, weights = size),
    glm(I(k / 8) ~ wt, family = binomial, data = d, weights = size)
  )
  for (m in models) {
    expect_identical(n_obs(m), 32L)
    expect_identical(n_obs(m, disaggregate = TRUE), 256L)
  }
  # binary responses have one trial per row
  m <- glm(mpg > 20 ~ wt, family = binomial, data = d)
  expect_identical(n_obs(m, disaggregate = TRUE), 32L)
})
