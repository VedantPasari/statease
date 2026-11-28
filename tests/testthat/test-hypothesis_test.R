
test_that("hypothesis_test performs one-sample t-test", {
  x <- c(45, 48, 52, 55, 49, 51, 54, 47)

  result <- hypothesis_test(x, mu = 50)

  expect_equal(result$Test, "One-sample t-test")
  expect_true(result$P_Value >= 0 && result$P_Value <= 1)
  expect_true(is.data.frame(result))
})

test_that("hypothesis_test performs independent two-sample t-test", {
  x <- c(10, 12, 14, 15, 16)
  y <- c(20, 22, 24, 25, 26)

  result <- hypothesis_test(x, y)

  expect_equal(result$Test, "Independent two-sample t-test")
})


test_that("hypothesis_test performs paired t-test", {
  before <- c(10, 12, 14, 15, 16)
  after <- c(12, 15, 15, 18, 19)

  result <- hypothesis_test(before, after, paired = TRUE)

  expect_equal(result$Test, "Paired t-test")
  expect_true(result$P_Value >= 0 && result$P_Value <= 1)
})


test_that("hypothesis_test validates paired sample lengths", {
  expect_error(
    hypothesis_test(c(1, 2, 3), c(4, 5), paired = TRUE)
  )
})
