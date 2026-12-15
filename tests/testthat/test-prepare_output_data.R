test_that("unified FDR is missing only where all test scores are missing", {
  qvalues <- rbind(
    one_comparison_missing = c(NA_real_, 0.02, NA_real_, NA_real_),
    mixed_scores = c(0.01, NA_real_, 0.04, NA_real_),
    all_missing = rep(NA_real_, 4)
  )

  unified <- PolySTest:::UnifyQvals(qvalues, NumComps = 2, NumTests = 2)

  expect_equal(unname(unified), rbind(c(NA_real_, 0.02),
                                      c(0.02, NA_real_),
                                      c(NA_real_, NA_real_)))
})
