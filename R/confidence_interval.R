
#' Calculate Confidence Intervals
#'
#' Calculates confidence intervals for the means
#' of numerical variables using the t-distribution.
#'
#' @param data A data frame containing numerical variables.
#' @param conf_level Confidence level between 0 and 1.
#' Defaults to 0.95.
#'
#' @return A data frame containing sample means,
#' standard errors and confidence interval limits.
#'
#' @importFrom stats qt sd
#' @export

confidence_interval <- function(data, conf_level = 0.95) {

  if (!is.data.frame(data)) {
    stop("Input must be a data frame.")
  }

  if (!is.numeric(conf_level) ||
      length(conf_level) != 1 ||
      !is.finite(conf_level) ||
      conf_level <= 0 || conf_level >= 1) {
    stop("Confidence level must be between 0 and 1.")
  }

  numeric_data <- data[
    sapply(data, is.numeric)
  ]

  if (ncol(numeric_data) == 0) {
    stop("No numerical columns found.")
  }

  results <- lapply(names(numeric_data), function(variable) {

    x <- numeric_data[[variable]]
    x <- x[is.finite(x)]

    n <- length(x)

    if (n < 2) {
      return(data.frame(
        Variable = variable,
        N = n,
        Mean = if (n == 1) mean(x) else NA_real_,
        SE = NA_real_,
        CI_Lower = NA_real_,
        CI_Upper = NA_real_
      ))
    }

    sample_mean <- mean(x)
    standard_error <- sd(x) / sqrt(n)

    critical_value <- qt(
      (1 + conf_level) / 2,
      df = n - 1
    )

    margin_error <- critical_value * standard_error

    data.frame(
      Variable = variable,
      N = n,
      Mean = sample_mean,
      SE = standard_error,
      CI_Lower = sample_mean - margin_error,
      CI_Upper = sample_mean + margin_error
    )
  })

  do.call(rbind, results)
}
