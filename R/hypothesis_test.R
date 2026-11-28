
#' Perform Hypothesis Testing
#'
#' Performs one-sample, independent two-sample,
#' or paired t-tests.
#'
#' @param x A numerical vector.
#' @param y An optional second numerical vector.
#' @param mu Hypothesised population mean for a one-sample test.
#' @param alternative Alternative hypothesis:
#' "two.sided", "less", or "greater".
#' @param paired Logical. Whether to perform a paired t-test.
#' @param conf_level Confidence level. Defaults to 0.95.
#'
#' @return A data frame containing test statistic,
#' degrees of freedom, p-value and conclusion.
#'
#' @export

hypothesis_test <- function(
    x,
    y = NULL,
    mu = 0,
    alternative = "two.sided",
    paired = FALSE,
    conf_level = 0.95
) {

  if (!is.numeric(x) || length(x) < 2) {
    stop("x must be a numerical vector with at least 2 values.")
  }

  if (!is.null(y) && !is.numeric(y)) {
    stop("y must be a numerical vector.")
  }

  if (!is.null(y) && paired && length(x) != length(y)) {
    stop("Paired samples must have equal lengths.")
  }

  if (!is.numeric(mu) || length(mu) != 1 || !is.finite(mu)) {
    stop("mu must be a single finite number.")
  }

  if (!alternative %in% c("two.sided", "less", "greater")) {
    stop("Invalid alternative hypothesis.")
  }

  if (!is.logical(paired) || length(paired) != 1 || is.na(paired)) {
    stop("paired must be TRUE or FALSE.")
  }

  if (!is.numeric(conf_level) ||
      length(conf_level) != 1 ||
      !is.finite(conf_level) ||
      conf_level <= 0 || conf_level >= 1) {
    stop("conf_level must be between 0 and 1.")
  }

  if (any(!is.finite(x))) {
    stop("x must contain only finite values.")
  }

  if (!is.null(y) && any(!is.finite(y))) {
    stop("y must contain only finite values.")
  }

  if (!is.null(y) && length(y) < 2) {
    stop("y must contain at least 2 values.")
  }

  if (!is.null(y) && paired && length(x) < 2) {
    stop("Paired samples must contain at least 2 pairs.")
  }

  test_type <- if (is.null(y)) {
    "One-sample t-test"
  } else if (paired) {
    "Paired t-test"
  } else {
    "Independent two-sample t-test"
  }

  test_result <- if (is.null(y)) {

    stats::t.test(
      x,
      mu = mu,
      alternative = alternative,
      conf.level = conf_level
    )

  } else {

    stats::t.test(
      x,
      y,
      paired = paired,
      alternative = alternative,
      conf.level = conf_level
    )
  }

  conclusion <- if (test_result$p.value < 0.05) {
    "Reject the null hypothesis"
  } else {
    "Fail to reject the null hypothesis"
  }

  data.frame(
    Test = test_type,
    Statistic = unname(test_result$statistic),
    Degrees_of_Freedom = unname(test_result$parameter),
    P_Value = test_result$p.value,
    Estimate = paste(
      round(test_result$estimate, 4),
      collapse = ", "
    ),
    CI_Lower = test_result$conf.int[1],
    CI_Upper = test_result$conf.int[2],
    Conclusion = conclusion
  )
}
