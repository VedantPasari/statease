
#' Perform Shapiro-Wilk Normality Test
#'
#' Tests whether numerical variables follow
#' a normal distribution.
#'
#' @param data A data frame containing numerical variables.
#'
#' @return A data frame containing W statistics,
#' p-values and test conclusions.
#'
#' @importFrom stats shapiro.test
#' @export

normality_test <- function(data) {

  if (!is.data.frame(data)) {
    stop("Input must be a data frame.")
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

    if (length(x) < 3 || length(x) > 5000) {
      return(data.frame(
        Variable = variable,
        W = NA_real_,
        P_Value = NA_real_,
        Conclusion = "Sample size must be between 3 and 5000"
      ))
    }

    if (length(unique(x)) < 2) {
      return(data.frame(
        Variable = variable,
        W = NA_real_,
        P_Value = NA_real_,
        Conclusion = "Insufficient variation"
      ))
    }

    test <- shapiro.test(x)

    conclusion <- if (test$p.value <= 0.05) {
      "Not normally distributed"
    } else {
      "Consistent with normality"
    }

    data.frame(
      Variable = variable,
      W = unname(test$statistic),
      P_Value = test$p.value,
      Conclusion = conclusion
    )
  })

  do.call(rbind, results)
}
