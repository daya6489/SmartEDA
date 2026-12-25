context("ExpOutliers")

test_that("missing values are not counted as outliers", {
  df <- data.frame(a = c(1:10, 100, NA, NA), b = c(1:11, NA, NA))
  res <- ExpOutliers(df, varlist = c("a", "b"))
  summ <- res$outlier_summary
  expect_equal(summ$a[summ$Category == "Num of outliers"], "1")
  expect_equal(summ$b[summ$Category == "Num of outliers"], "0")
  # no treatment columns for a variable without outliers
  expect_equal(grep("^out_", names(res$outlier_data), value = TRUE), "out_cap_a")
})
