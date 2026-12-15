test_that("rp_unpaired returns correct output structure", {
  tData <- matrix(rnorm(1000), nrow = 100)
  trefData <- matrix(rnorm(1000), nrow = 100)
  result <- rp_unpaired(tData, trefData)

  expect_type(result, "list")
  expect_true(all(c("pRPvalues", "qRPvalues") %in% names(result)))
  expect_type(result$pRPvalues, "double")
  expect_type(result$qRPvalues, "double")
})

test_that("rp_unpaired averages only usable random pairings", {
  features <- paste0("feature", 1:11)
  tData <- cbind(1:11, c(1:10, NA_real_), NA_real_)
  trefData <- matrix(c(0, 0, NA_real_), nrow = length(features), ncol = 3, byrow = TRUE)
  rownames(tData) <- rownames(trefData) <- features

  # Every usable pairing produces the same two differences for the first
  # ten rows. The last row can never produce two differences.
  differences <- tData - trefData
  expected <- 2 * min(RPStats(differences, 3)[1], RPStats(-differences, 3)[1])
  result <- rp_unpaired(tData, trefData)

  expect_lt(expected, 1)
  expect_equal(result$pRPvalues[[1]], expected)
  expect_identical(result$pRPvalues[[11]], NA_real_)
  expect_identical(result$qRPvalues[[11]], NA_real_)
})
