
#' Detect Outliers Using the IQR Method
#'
#' Identifies outliers in numerical variables
#' using the Interquartile Range method.
#'
#' @param data A data frame containing numerical variables.
#'
#' @return A data frame containing variable names,
#' outlier values and their positions.
#'
#' @importFrom stats quantile
#' @export

outlier_detect <- function(data) {

  if (!is.data.frame(data)) {
    stop("Input must be a data frame.")
  }

  numeric_data <- data[
    sapply(data, is.numeric)
  ]

  if (ncol(numeric_data) == 0) {
    stop("No numerical columns found.")
  }

  results <- list()

  for (variable in names(numeric_data)) {

    x <- numeric_data[[variable]]

    valid_values <- x[!is.na(x)]

    if (length(valid_values) < 2) {
      next
    }

    Q1 <- quantile(valid_values, 0.25)
    Q3 <- quantile(valid_values, 0.75)

    IQR_value <- Q3 - Q1

    lower_limit <- Q1 - 1.5 * IQR_value
    upper_limit <- Q3 + 1.5 * IQR_value

    outlier_positions <- which(
      !is.na(x) &
        (x < lower_limit | x > upper_limit)
    )

    if (length(outlier_positions) > 0) {

      results[[variable]] <- data.frame(
        Variable = variable,
        Position = outlier_positions,
        Outlier_Value = x[outlier_positions],
        Lower_Limit = as.numeric(lower_limit),
        Upper_Limit = as.numeric(upper_limit)
      )
    }
  }

  if (length(results) == 0) {
    return(data.frame(
      Variable = character(),
      Position = integer(),
      Outlier_Value = numeric(),
      Lower_Limit = numeric(),
      Upper_Limit = numeric()
    ))
  }

  return(do.call(rbind, results))
}
