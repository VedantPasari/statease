test_that("descriptive_stats calculates mean correctly", {

  data <- data.frame(
    marks = c(10, 20, 30)
  )

  result <- descriptive_stats(data)

  expect_equal(result$Mean, 20)
  expect_equal(result$Median, 20)
  expect_equal(result$Minimum, 10)
  expect_equal(result$Maximum, 30)

})
