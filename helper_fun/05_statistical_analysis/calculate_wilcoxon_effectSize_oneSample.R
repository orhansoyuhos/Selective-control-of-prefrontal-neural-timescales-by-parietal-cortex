#' Perform One-Sample Wilcoxon Test and Calculate Effect Size
#'
#' Conducts a one-sample Wilcoxon signed-rank test and calculates the rank
#' biserial correlation as an effect size.
#'
#' @param group A numeric vector of data.
#' @param mu The value to test against (defaults to 0).
#' @return A list containing the p-value, test statistic (W), effect size, and median.

calculate_wilcoxon_effectSize_oneSample <- function(group, mu = 0) {
  wilcox_test <- wilcox.test(group, mu = mu, conf.int = TRUE)
  p_value <- wilcox_test$p.value
  W <- wilcox_test$statistic
  N <- length(group)
  
  ranks <- rank(abs(group - mu))
  R_positive <- sum(ranks[group > mu])
  R_negative <- sum(ranks[group < mu])
  rank_biserial_correlation <- (R_positive - R_negative) / (N * (N + 1) / 2)
  
  median_group <- median(group)
  
  cat("Wilcoxon test statistic:", W, "\n")
  cat("p-value:", p_value, "\n")
  cat("Rank Biserial Correlation Effect Size:", rank_biserial_correlation, "\n")
  cat("Group Median:", median_group, "\n")
  
  return(list(
    p_value = p_value,
    W_statistic = W,
    effect_size = rank_biserial_correlation,
    median_group = median_group
  ))
}