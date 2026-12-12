skip_if_not_installed("metafor")

test_that("get_data() for rma models accepts additional_variables", {
  set.seed(1)
  dat <- data.frame(
    study = paste0("s", 1:12),
    yi = rnorm(12, 0.3, 0.2),
    vi = runif(12, 0.01, 0.05),
    ablat = runif(12, 10, 50),
    year = sample(1950:1980, 12)
  )
  m <- metafor::rma(yi, vi, mods = ~ ablat + year, data = dat)

  # TRUE returns all variables of the data, plus the weights
  out <- get_data(m, additional_variables = TRUE)
  expect_true(all(c(colnames(dat), "Weights") %in% colnames(out)))
  expect_identical(nrow(out), 12L)

  # a character vector adds variables to the ones the model needs
  out <- get_data(m, additional_variables = "study")
  expect_true(all(c("yi", "vi", "ablat", "year", "study", "Weights") %in% colnames(out)))
  expect_identical(out$study, dat$study)

  # the default is unchanged
  expect_named(
    get_data(m),
    c("yi", "ablat", "year", "vi", "Weights"),
    ignore.order = TRUE
  )
})

test_that("get_data() for rma models works for models fitted in a function", {
  fit <- function() {
    set.seed(2)
    local_data <- data.frame(
      yi = rnorm(10, 0.3, 0.2),
      vi = runif(10, 0.01, 0.05),
      x = runif(10)
    )
    metafor::rma(yi, vi, mods = ~x, data = local_data)
  }
  m <- fit()
  out <- get_data(m, verbose = FALSE)
  expect_identical(nrow(out), 10L)
  expect_true(all(c("yi", "vi", "x") %in% colnames(out)))
  expect_equal(out$yi, m$data$yi, ignore_attr = TRUE)
})
