test_that("format_table can include random-effect groups in parameter labels", {
  parameters <- data.frame(
    Parameter = factor(c(
      "(Intercept)",
      "SD (Intercept)",
      "SD (Intercept)",
      "Cor (Intercept, slope)",
      "SD (Observations)",
      "SD (Intercept: site)",
      "SD (Slope)",
      "SD (Fixed)"
    )),
    Group = factor(c("", "cyl", "gear", "site", "Residual", "site", NA, "site")),
    Effects = c("fixed", rep("random", 6), "fixed"),
    Coefficient = seq_len(8),
    stringsAsFactors = FALSE
  )
  default <- format_table(parameters)
  labelled <- format_table(parameters, group_in_parameter = TRUE)

  expect_identical(default$Parameter, as.character(parameters$Parameter))
  expect_identical(
    labelled$Parameter,
    c(
      "(Intercept)",
      "SD (Intercept: cyl)",
      "SD (Intercept: gear)",
      "Cor (Intercept, slope: site)",
      "SD (Observations)",
      "SD (Intercept: site)",
      "SD (Slope)",
      "SD (Fixed)"
    )
  )
  expect_identical(labelled$Group, default$Group)
  expect_identical(labelled$Coefficient, default$Coefficient)
})

test_that("format_table handles a group option without a Group column", {
  parameters <- data.frame(
    Parameter = "SD (Intercept)",
    Coefficient = 1,
    stringsAsFactors = FALSE
  )

  expect_identical(
    format_table(parameters, group_in_parameter = TRUE),
    format_table(parameters)
  )
})

test_that("format_table respects a random-effect grouping factor named Residual", {
  parameters <- data.frame(
    Parameter = c("SD (Intercept)", "SD (Observations)"),
    Group = "Residual",
    stringsAsFactors = FALSE
  )

  labelled <- format_table(parameters, group_in_parameter = TRUE)
  expect_identical(labelled$Parameter, c("SD (Intercept: Residual)", "SD (Observations)"))
})

test_that("format_table uses the reported degrees of freedom when other cells are blank or missing", {
  rows <- data.frame(
    Parameter = letters[1:3],
    t = 1:3,
    df = c("12", "", NA),
    stringsAsFactors = FALSE
  )
  expect_true("t(12)" %in% names(format_table(rows, pretty_names = FALSE)))

  names(rows)[2:3] <- c("Chi2", "df_error")
  expect_true("Chi2(12)" %in% names(format_table(rows, pretty_names = FALSE)))
})
