
#' Calculate Descriptive Statistics
#'
#' Calculates basic descriptive statistics
#' for all numerical variables in a data frame.
#'
#' @param data A data frame containing numerical variables.
#'
#' @return A data frame containing descriptive statistics.
#'
#' @importFrom stats median sd var
#' @export

descriptive_stats <- function(data) {

  if (!is.data.frame(data)) {
    stop("Input must be a data frame.")
  }

  numeric_data <- data[
    sapply(data, is.numeric)
  ]

  if (ncol(numeric_data) == 0) {
    stop("No numerical columns found.")
  }

  calculate_stats <- function(x) {

    x <- x[!is.na(x)]

    if (length(x) == 0) {
      return(c(
        Mean = NA, Median = NA, SD = NA,
        Variance = NA, Minimum = NA, Maximum = NA
      ))
    }

    c(
      Mean = mean(x),
      Median = median(x),
      SD = if (length(x) > 1) sd(x) else NA,
      Variance = if (length(x) > 1) var(x) else NA,
      Minimum = min(x),
      Maximum = max(x)
    )
  }

  result <- as.data.frame(
    t(vapply(
      numeric_data,
      calculate_stats,
      numeric(6)
    ))
  )

  result$Variable <- rownames(result)
  rownames(result) <- NULL

  result <- result[, c(
    "Variable", "Mean", "Median", "SD",
    "Variance", "Minimum", "Maximum"
  )]

  return(result)
}
