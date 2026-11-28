
test_that("confidence_interval calculates intervals correctly", {

  data <- data.frame(
    marks = c(10, 20, 30, 40, 50)
  )

  result <- confidence_interval(data)

  expect_equal(result$Mean, 30)
  expect_equal(result$N, 5)
  expect_true(result$CI_Lower < result$Mean)
  expect_true(result$CI_Upper > result$Mean)

})

test_that("confidence_interval validates confidence level", {

  data <- data.frame(x = c(1, 2, 3, 4))

  expect_error(
    confidence_interval(data, conf_level = 1.5)
  )

})
