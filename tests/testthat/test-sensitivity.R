test_that("sensitivity handles asymmetric priors and floating-point endpoint bounds", {
  data(coloc_test_data)
  d1 <- coloc_test_data$D1
  d2 <- coloc_test_data$D2

  # p1 > p2 previously failed because upper bound used min(p1, p1) > p2
  res_asym <- suppressMessages(coloc.abf(d1, d2, p1 = 1e-4, p2 = 1e-5, p12 = 1e-6))
  s_asym <- suppressMessages(sensitivity(res_asym, rule = "H4 > 0.5", doplot = FALSE))
  expect_equal(nrow(s_asym), 100)
  expect_true(all(s_asym$p12 >= 1e-4 * 1e-5 & s_asym$p12 <= 1e-5))

  # p1 = p2 = 1e-5 and large-region adjusted priors previously failed due to
  # 10^log10(p1*p2) drifting below p1*p2 in floating point (issue #206)
  for (p in c(1e-5, 1 / 46331)) {
    res_fp <- suppressMessages(coloc.abf(d1, d2, p1 = p, p2 = p, p12 = p / 10))
    s_fp <- suppressMessages(sensitivity(res_fp, rule = "H4 > 0.5", doplot = FALSE))
    expect_equal(nrow(s_fp), 100)
    expect_false(anyNA(s_fp$PP.H4.abf))
  }
})
