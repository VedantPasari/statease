
#' Summarise Missing Values
#'
#' Calculates the number and percentage of missing
#' values in each column of a data frame.
#'
#' @param data A data frame.
#'
#' @return A data frame containing missing value counts
#' and percentages for each variable.
#'
#' @export

missing_summary <- function(data) {

  # Validate input
  if (!is.data.frame(data)) {
    stop("Input must be a data frame.")
  }

  if (ncol(data) == 0) {
    stop("Data frame must contain at least one column.")
  }

  # Count missing values
  missing_count <- vapply(
    data,
    function(x) sum(is.na(x)),
    numeric(1)
  )

  # Calculate percentages
  total_rows <- nrow(data)

  missing_percent <- if (total_rows > 0) {
    (missing_count / total_rows) * 100
  } else {
    rep(NA_real_, ncol(data))
  }

  # Create result
  result <- data.frame(
    Variable = names(data),
    Missing_Count = as.integer(missing_count),
    Missing_Percentage = round(missing_percent, 2)
  )

  return(result)
}
