#' Perform Two-Sample Wilcoxon Test and Calculate Effect Size
#'
#' Conducts a two-sample Wilcoxon rank-sum (unpaired) or signed-rank (paired)
#' test and calculates the rank biserial correlation as an effect size.
#'
#' @param group1 A numeric vector for the first group.
#' @param group2 A numeric vector for the second group.
#' @param paired A logical indicating whether the test should be paired (defaults to TRUE).
#' @return A list containing the p-value, test statistic (W), effect size, and medians/means of both groups.

calculate_wilcoxon_effectSize_twoSample <- function(group1, group2, paired = TRUE) {
  wilcox_test <- wilcox.test(group1, group2, paired = paired, conf.int = TRUE)
  p_value <- wilcox_test$p.value
  W <- wilcox_test$statistic
  
  if (paired) {
    differences <- group1 - group2
    ranks <- rank(abs(differences))
    R_positive <- sum(ranks[differences > 0])
    R_negative <- sum(ranks[differences < 0])
    N <- length(differences)
    rank_biserial_correlation <- (R_positive - R_negative) / (N * (N + 1) / 2)
  } else {
    n1 <- length(group1)
    n2 <- length(group2)
    rank_biserial_correlation <- (2 * as.numeric(W)) / (n1 * n2) - 1
  }
  
  median_group1 <- median(group1)
  median_group2 <- median(group2)
  mean_group1 <- mean(group1)
  mean_group2 <- mean(group2)
  
  cat("Wilcoxon test statistic:", W, "\n")
  cat("p-value:", p_value, "\n")
  cat("Rank Biserial Correlation Effect Size:", rank_biserial_correlation, "\n")
  
  return(list(
    p_value = p_value,
    W_statistic = W,
    effect_size = rank_biserial_correlation,
    median_group1 = median_group1,
    median_group2 = median_group2,
    mean_group1 = mean_group1,
    mean_group2 = mean_group2
  ))
}