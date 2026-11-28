
test_that("regression_summary fits a linear model", {
  result <- regression_summary(
    mpg ~ wt,
    data = mtcars
  )

  expect_true(is.list(result))
  expect_true(inherits(result$model, "lm"))
})

test_that("regression_summary returns coefficient estimates", {
  result <- regression_summary(
    mpg ~ wt,
    data = mtcars
  )

  expect_true("Estimate" %in% names(result$coefficients))
  expect_true("P_Value" %in% names(result$coefficients))
  expect_equal(nrow(result$coefficients), 2)
})

test_that("regression_summary calculates model statistics", {
  result <- regression_summary(
    mpg ~ wt,
    data = mtcars
  )

  expect_true(result$model_statistics$R_Squared > 0)
  expect_true(
    result$model_statistics$R_Squared <= 1
  )
  expect_equal(
    result$model_statistics$Observations,
    32
  )
})

test_that("regression_summary validates inputs", {
  expect_error(
    regression_summary(mpg ~ wt, data = "mtcars")
  )

  expect_error(
    regression_summary("mpg ~ wt", data = mtcars)
  )
})
