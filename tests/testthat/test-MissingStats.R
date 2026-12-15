test_that("Miss Test scores features observed in either condition", {
  data <- rbind(
    one_condition = c(NA_real_, NA_real_, 5, NA_real_, NA_real_, 6),
    entirely_missing = rep(NA_real_, 6)
  )
  comparisons <- rbind(c(1, 1), c(2, 3))

  design <- MissingStatsDesign(data, comparisons, NumCond = 3, NumReps = 2)
  reference <- MissingStats(data, NumCond = 3, NumReps = 2)

  expect_equal(reference, design)
  for (scores in design) {
    expect_true(all(is.na(scores[, 1])))
    expect_true(is.na(scores["entirely_missing", 2]))
    expect_true(is.finite(scores["one_condition", 2]))
  }
})
