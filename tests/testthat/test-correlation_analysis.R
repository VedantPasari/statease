
test_that("correlation_analysis calculates correlations", {

  data <- data.frame(
    x = c(1, 2, 3, 4),
    y = c(2, 4, 6, 8),
    z = c(4, 3, 2, 1)
  )

  result <- correlation_analysis(data)

  expect_equal(result["x", "y"], 1)
  expect_equal(result["x", "z"], -1)
  expect_true(is.matrix(result))

})

test_that("correlation_analysis supports Spearman", {

  data <- data.frame(
    x = c(1, 2, 3, 4),
    y = c(4, 3, 2, 1)
  )

  result <- correlation_analysis(data, method = "spearman")

  expect_equal(result["x", "y"], -1)

})
