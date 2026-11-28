test_that("outlier_detect identifies outliers correctly", {

  data <- data.frame(
    marks = c(70, 75, 80, 85, 90, 95, 100, 200)
  )

  result <- outlier_detect(data)

  expect_equal(nrow(result), 1)
  expect_equal(result$Outlier_Value, 200)
  expect_equal(result$Variable, "marks")

})
