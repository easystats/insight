skip_if_not_installed("datawizard")
skip_if_not_installed("bayestestR")

test_that("format_standardize, standardized values", {
  expect_identical(
    format_standardize(c(-1, 0, 1), digits = 0),
    factor(c("-1 SD", "Mean", "+1 SD"), levels = c("+1 SD", "Mean", "-1 SD"))
  )
  # center and scale stored as attributes
  expect_identical(
    format_standardize(datawizard::standardize(mtcars$wt)),
    format_standardize(mtcars$wt, reference = mtcars$wt)
  )
})

test_that("format_standardize, values on the scale of the reference", {
  ref <- bayestestR::distribution_normal(1000)
  expect_identical(
    format_standardize(c(-1, 0, 1, 2), reference = ref, digits = 0),
    factor(
      c("-1 SD", "Mean", "+1 SD", "+2 SD"),
      levels = c("+2 SD", "+1 SD", "Mean", "-1 SD")
    )
  )
  expect_identical(
    format_standardize(c(-1, 0, 1, 2), reference = ref, robust = TRUE, digits = 0),
    factor(
      c("-1 MAD", "Median", "+1 MAD", "+2 MAD"),
      levels = c("+2 MAD", "+1 MAD", "Median", "-1 MAD")
    )
  )
  expect_identical(
    as.character(format_standardize(
      c(-1, 0, 1, 2),
      reference = ref,
      robust = TRUE,
      digits = 2,
      protect_integers = FALSE
    )),
    c("-1.00 MAD", "Median", "+1.00 MAD", "+2.00 MAD")
  )
  # center and scale stored as attributes of the reference
  expect_identical(
    as.character(format_standardize(
      c(2.5, 3.2, 4),
      reference = datawizard::standardize(mtcars$wt)
    )),
    c("-0.7 SD", "Mean", "+0.8 SD")
  )
  # the robust attribute of the reference is used
  out <- format_standardize(datawizard::standardize(mtcars$wt, robust = TRUE))
  expect_true(all(endsWith(levels(out), "MAD") | levels(out) == "Median"))
})

test_that("format_standardize, x with the same values as the reference", {
  # before, `x` was not standardized when it equaled `reference`
  expect_identical(
    as.character(format_standardize(c(1, 2, 3), reference = c(1, 2, 3))),
    c("-1 SD", "Mean", "+1 SD")
  )
})

test_that("format_standardize, protect_integers", {
  expect_identical(
    as.character(format_standardize(c(-1, 0, 1))),
    c("-1 SD", "Mean", "+1 SD")
  )
  expect_identical(
    as.character(format_standardize(c(-1, 0, 1), protect_integers = FALSE)),
    c("-1.0 SD", "Mean", "+1.0 SD")
  )
})

test_that("format_standardize, missing values", {
  expect_identical(
    format_standardize(c(-1, NA, 1)),
    factor(c("-1 SD", NA, "+1 SD"), levels = c("+1 SD", "-1 SD"))
  )
  expect_identical(
    format_standardize(c(4, NA, 6), reference = c(4, 5, 6, NA)),
    factor(c("-1 SD", NA, "+1 SD"), levels = c("+1 SD", "-1 SD"))
  )
})

test_that("format_standardize, validates x", {
  expect_error(format_standardize("a"), "numeric vector", fixed = TRUE)
})
