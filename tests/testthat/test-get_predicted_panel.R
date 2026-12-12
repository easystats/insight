skip_on_cran()
skip_if_not_installed("plm")
skip_if_not_installed("panelr")

data("Produc", package = "plm")
m_plm <- plm::plm(
  pcap ~ hwy + water,
  data = Produc,
  effect = "twoway",
  index = c("state", "year"),
  model = "within"
)
data("WageData", package = "panelr")
wages <- panelr::panel_data(WageData, id = id, wave = t)
m_wbm <- panelr::wbm(lwage ~ lag(union) + wks | blk + fem, data = wages)

test_that("get_predicted, plm", {
  # no warning about failed standard errors
  expect_no_warning(p <- get_predicted(m_plm))
  expect_length(p, nrow(Produc))
  expect_equal(as.vector(p), as.vector(predict(m_plm)), tolerance = 1e-6)

  nd <- Produc[c(1, 20, 40), ]
  p <- suppressWarnings(get_predicted(m_plm, data = nd))
  expect_length(p, 3)
  expect_equal(
    as.vector(p),
    as.vector(suppressWarnings(predict(m_plm, newdata = nd))),
    tolerance = 1e-6
  )
  expect_s3_class(as.data.frame(p), "data.frame")
  msgs <- character()
  withCallingHandlers(
    get_predicted(m_plm, data = nd, ci = 0.95),
    warning = function(w) {
      msgs <<- c(msgs, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_true(any(grepl("Confidence intervals", msgs, fixed = TRUE)))
})

test_that("get_predicted, panelr::wbm", {
  expect_no_error(p <- get_predicted(m_wbm))
  expect_length(p, length(predict(m_wbm)))
  expect_equal(as.vector(p), as.vector(predict(m_wbm)), tolerance = 1e-6)
  p2 <- get_predicted(m_wbm, data = as.data.frame(wages)[1:5, ])
  expect_length(p2, 5)
})
