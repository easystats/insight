skip_on_cran()
skip_if_not_installed("spatialreg")
skip_if_not_installed("spdep")

data(oldcol, package = "spdep")
lw <- spdep::nb2listw(COL.nb)
m_lag <- spatialreg::lagsarlm(CRIME ~ INC + HOVAL, data = COL.OLD, listw = lw)
m_err <- spatialreg::errorsarlm(CRIME ~ INC + HOVAL, data = COL.OLD, listw = lw)

test_that("model_info, Sarlm", {
  for (m in list(m_lag, m_err)) {
    expect_true(model_info(m)$is_linear)
    expect_false(model_info(m)$is_binomial)
    expect_identical(link_function(m)(1), 1)
    expect_identical(link_inverse(m)(1), 1)
  }
})
