
#' Summarise a Linear Regression Model
#'
#' Fits a linear regression model and returns its
#' coefficient table and model-level statistics.
#'
#' @param formula A formula describing the regression model.
#' @param data A data frame containing the variables.
#'
#' @return A list containing the coefficient table,
#' model statistics and fitted model.
#'
#' @export

regression_summary <- function(formula, data) {

  if (!is.data.frame(data)) {
    stop("Input data must be a data frame.")
  }

  if (!inherits(formula, "formula")) {
    stop("Formula must be a valid R formula.")
  }

  model <- stats::lm(
    formula = formula,
    data = data
  )

  model_result <- summary(model)

  # Extract regression coefficients
  coefficients <- as.data.frame(
    model_result$coefficients
  )

  names(coefficients) <- c(
    "Estimate",
    "Std_Error",
    "t_Value",
    "P_Value"
  )

  coefficients$Variable <- rownames(coefficients)
  rownames(coefficients) <- NULL

  coefficients <- coefficients[, c(
    "Variable",
    "Estimate",
    "Std_Error",
    "t_Value",
    "P_Value"
  )]

  # Extract F-statistic and its p-value
  f_statistic <- model_result$fstatistic

  if (is.null(f_statistic)) {
    f_value <- NA_real_
    f_p_value <- NA_real_
  } else {
    f_value <- unname(f_statistic[1])

    f_p_value <- stats::pf(
      f_value,
      unname(f_statistic[2]),
      unname(f_statistic[3]),
      lower.tail = FALSE
    )
  }

  # Model-level statistics
  model_statistics <- data.frame(
    R_Squared = model_result$r.squared,
    Adjusted_R_Squared = model_result$adj.r.squared,
    Residual_Std_Error = model_result$sigma,
    F_Statistic = f_value,
    F_P_Value = f_p_value,
    Observations = stats::nobs(model)
  )

  return(list(
    coefficients = coefficients,
    model_statistics = model_statistics,
    model = model
  ))
}
