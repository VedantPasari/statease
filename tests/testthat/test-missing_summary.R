test_that("missing_summary calculates missing values correctly", {

  data <- data.frame(
    x = c(1, 2, NA, 4),
    y = c(NA, 2, 3, NA)
  )

  result <- missing_summary(data)

  expect_equal(result$Missing_Count, c(1L, 2L))
  expect_equal(result$Missing_Percentage, c(25, 50))

})
