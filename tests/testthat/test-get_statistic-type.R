skip_if_not_installed("mgcv")

test_that("get_statistic() names the statistic of each GAM term", {
  m <- mgcv::gam(mpg ~ s(wt) + cyl, data = mtcars)
  out <- get_statistic(m)
  expect_identical(
    attr(out, "statistic_type"),
    c("(Intercept)" = "t", cyl = "t", "s(wt)" = "F")
  )
  expect_named(attr(out, "statistic_type"), out$Parameter)

  m <- mgcv::gam(am ~ s(wt) + cyl, data = mtcars, family = binomial())
  expect_identical(
    unname(attr(get_statistic(m), "statistic_type")),
    c("z", "z", "Chi2")
  )

  # models without smooth terms
  m <- mgcv::gam(mpg ~ cyl, data = mtcars)
  expect_identical(
    unname(attr(get_statistic(m), "statistic_type")),
    c("t", "t")
  )
})

test_that("get_statistic() handles SCAM summary tables", {
  scam_summary <- structure(
    list(
      p.table = matrix(
        c(2, 1, 2, 0.1),
        nrow = 1,
        dimnames = list("(Intercept)", c("Estimate", "Std. Error", "t value", "Pr(>|t|)"))
      ),
      s.table = matrix(
        c(1, 1, 4, 0.2),
        nrow = 1,
        dimnames = list("s(wt)", c("edf", "Ref.df", "F", "p-value"))
      )
    ),
    class = "summary.scam"
  )

  out <- get_statistic(scam_summary)
  expect_identical(out$Statistic, c(2, 4))
  expect_identical(attr(out, "statistic_type"), c("(Intercept)" = "t", "s(wt)" = "F"))
})
