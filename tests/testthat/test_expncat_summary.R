context("Frequency and custom tables")

test_that("test normal function", {
  expect_error(ExpCTable(mtcars, Target = "mpg", margin = 1, clim = 10,
                         nlim = 3, bin = 100, per = FALSE))
})

test_that("test input object", {
  expect_error(ExpNumViz(data = vector))
  df <- data.frame(Xvar = c(rep("A", 2), rep("B", 2), rep("C", 2)),
                   Yvar = c(rep("SD", 2), rep("PP", 4)))
  ft <- ExpCTable(df)
  tot_freq <-  ft$Frequency[4]
  expect_equal(tot_freq, 6)
  expect_length(ft$Frequency, 7)

})

test_that("test output object", {
  plotlst <- ExpCTable(mtcars)
  str(plotlst)
  expect_output(str(plotlst), "21 obs")
  expect_output(str(plotlst), "5 variables")
  expect_true(is.data.frame(plotlst))
  expect_true(is.data.frame(plotlst))
  expect_s3_class(plotlst, "SmartEDA")
})

test_that("weight is applied to cross tables", {
  df <- data.frame(x = c("a", "a", "b", "b"), y = c("u", "v", "u", "v"),
                   w = c(10, 1, 2, 5))
  ct <- ExpCTable(df, Target = "y", weight = "w", nlim = 1, per = TRUE)
  expect_equal(ct[["y:u"]], c(10, 2, 12, 83.33, 16.67, 100))
  expect_equal(ct[["y:v"]], c(1, 5, 6, 16.67, 83.33, 100))
  expect_equal(ct$TOTAL, c(11, 7, 18, 61.11, 38.89, 100))
})
