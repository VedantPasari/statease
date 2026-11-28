
#' Perform Correlation Analysis
#'
#' Calculates the correlation matrix for numerical
#' variables in a data frame.
#'
#' @param data A data frame containing numerical variables.
#' @param method Correlation method: "pearson",
#' "spearman", or "kendall". Defaults to "pearson".
#'
#' @return A correlation matrix.
#'
#' @export

correlation_analysis <- function(data, method = "pearson") {

  if (!is.data.frame(data)) {
    stop("Input must be a data frame.")
  }

  if (!method %in% c("pearson", "spearman", "kendall")) {
    stop("Method must be pearson, spearman, or kendall.")
  }

  numeric_data <- data[
    sapply(data, is.numeric)
  ]

  if (ncol(numeric_data) < 2) {
    stop("At least two numerical variables are required.")
  }

  result <- stats::cor(
    numeric_data,
    use = "pairwise.complete.obs",
    method = method
  )

  return(result)
}
