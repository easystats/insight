test_that("clean_names() returns all variables of smooth terms, #553", {
  expect_identical(
    clean_names(c(
      "s(x1, x2)",
      "te(x0, x1, k = 7)",
      "ti(x1, x2, k = 5)",
      "t2(x1, x2)",
      "te(x1, x2, k = c(5, 5), bs = c(\"cr\", \"cr\"))",
      "s(x1, x2, k = c(5, 5))",
      "s(x1, by = g)",
      "s(log(x1))"
    )),
    c("x1, x2", "x0, x1", "x1, x2", "x1, x2", "x1, x2", "x1, x2", "x1", "log(x1)")
  )
})

skip_if_not_installed("mgcv")

set.seed(2)
dat <- mgcv::gamSim(1, n = 200, dist = "normal", scale = 2, verbose = FALSE)
m_te <- mgcv::gam(y ~ s(x0) + te(x1, x2) + x3, data = dat)
m_s <- mgcv::gam(y ~ s(x0) + s(x1, x2) + x3, data = dat)

test_that("variables of each smooth term, #553", {
  smooth_terms <- find_smooth(m_te, flatten = TRUE)
  expect_identical(
    stats::setNames(clean_names(smooth_terms), smooth_terms),
    c(`s(x0)` = "x0", `te(x1, x2)` = "x1, x2")
  )
})

test_that("get_datagrid() fixes all variables of smooth terms", {
  for (m in list(m_te, m_s)) {
    grid <- get_datagrid(m, include_smooth = FALSE)
    expect_named(grid, "x3")
    expect_identical(nrow(grid), 10L)

    grid <- get_datagrid(m, by = "x3", include_smooth = "fixed")
    expect_identical(nrow(grid), 10L)
    expect_true(all(vapply(grid[c("x0", "x1", "x2")], function(i) length(unique(i)) == 1, logical(1))))
  }
})

test_that("get_predicted() with include_smooth = FALSE uses all smooth variables", {
  new_data <- data.frame(x0 = 0.5, x3 = 0.5)
  for (m in list(m_te, m_s)) {
    p <- get_predicted(m, data = new_data, include_smooth = FALSE)
    # smooth variables are set to their mean
    expected <- stats::predict(
      m,
      newdata = data.frame(x0 = mean(dat$x0), x1 = mean(dat$x1), x2 = mean(dat$x2), x3 = 0.5)
    )
    expect_equal(as.numeric(p), as.numeric(expected), tolerance = 1e-8)
  }
})
