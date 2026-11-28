test_that("normality_test returns correct columns", {

  data <- data.frame(
    marks = c(10, 12, 14, 15, 16, 18, 20, 22)
  )

  result <- normality_test(data)

  expect_true(is.data.frame(result))
  expect_named(
    result,
    c("Variable", "W", "P_Value", "Conclusion")
  )

  expect_true(result$P_Value >= 0 &&
                result$P_Value <= 1)

})
