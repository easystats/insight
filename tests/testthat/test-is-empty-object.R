test_that("is_empty_object works as expected", {
  # not empty
  expect_false(is_empty_object(list(NULL, 1, c(NA, NA))))
  expect_false(is_empty_object(c(1, NA, NA)))
  expect_false(is_empty_object(""))

  # empty
  expect_true(is_empty_object(logical(0)))
  expect_true(is_empty_object(NULL))
  expect_true(is_empty_object(list(NULL, list(NULL, NULL))))
  expect_true(is_empty_object(NA))
  expect_true(is_empty_object(c()))
  expect_true(is_empty_object(list()))
})

test_that("is_empty_object works for data frames with missing values", {
  expect_true(is_empty_object(data.frame(a = c(NA, NA))))
  expect_true(is_empty_object(data.frame(a = c(NA, NA), b = c(NA_character_, NA))))
  expect_false(is_empty_object(data.frame(a = c(NA, NA), b = c(1, NA))))
  expect_false(is_empty_object(data.frame(a = c(1, NA), b = c(NA, NA))))
  expect_true(is_empty_object(data.frame(a = numeric())))
})

test_that("export_table() returns NULL for data frames with only missing values", {
  expect_null(suppressMessages(export_table(data.frame(a = c(NA_real_, NA)))))
})
