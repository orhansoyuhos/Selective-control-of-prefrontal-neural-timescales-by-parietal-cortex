#' Permutation Test for Robust Linear Model Coefficients
#'
#' Performs a permutation test to assess the significance of coefficients from a
#' robust linear model (`MASS::rlm`). It generates null distributions for each
#' coefficient by shuffling the dependent variable and plots the results.
#'
#' @param data The data frame containing the variables for the model.
#' @param formula The model formula.
#' @param dependent_var The name of the dependent variable (string).
#' @param seed_n A random seed for reproducibility.
#' @param num_permutations The number of permutations to run.
#' @param x_pos_list A list specifying the x-position for significance annotations on the plots.
#' @return A list containing a list of ggplot objects for the null distributions (`GGPLOTS`),
#'   the `observed_coeffs`, and a vector of `p_values`.

rlm_permutation_test_coeffs <- function(data, formula, dependent_var, seed_n, num_permutations = 10000, x_pos_list = NULL) {
  
  set.seed(seed_n)
  
  original_model <- rlm(formula, data = data)
  observed_coeffs <- coef(original_model)
  
  predictors <- all.vars(formula)[-1]
  permuted_coeffs <- list()
  for (pred in predictors) {
    permuted_coeffs[[pred]] <- numeric(num_permutations)
  }
  
  original_dependent_values <- data[[dependent_var]]
  for (i in 1:num_permutations) {
    permuted_data <- data
    permuted_data[[dependent_var]] <- sample(original_dependent_values)
    permuted_model <- rlm(formula, data = permuted_data)
    for (pred in predictors) {
      permuted_coeffs[[pred]][i] <- coef(permuted_model)[pred]
    }
  }
  
  color_scatter <- c("#D55C7D", "#BAD55C", "#5CD5B4", "#FF7F50", "#505050")
  color_line <- c("#CA345D", "#A9CA34", "#34CAA1", "#FF6347", "#303030")
  
  p_values <- numeric(length(predictors))
  names(p_values) <- predictors
  
  GGPLOTS <- vector('list', length(predictors))
  
  for (i in seq_along(predictors)) {
    pred <- predictors[i]
    observed_coeff <- observed_coeffs[pred]
    coeffs_df <- data.frame(PermutedCoeffs = permuted_coeffs[[pred]])
    
    p_val <- mean(abs(permuted_coeffs[[pred]]) >= abs(observed_coeff))
    p_values[pred] <- p_val
    
    significance_label <- ifelse(p_val < 0.001, "***",
                                 ifelse(p_val < 0.01, "**",
                                        ifelse(p_val < 0.05, "*", "ns")))
    
    signif_text_size <- ifelse(p_val >= 0.05, 8, 16)
    
    if (is.null(x_pos_list)) {
      if (observed_coeff < mean(coeffs_df$PermutedCoeffs)) {
        x_pos <- Inf
        hjust_val <- 1
      } else {
        x_pos <- -Inf
        hjust_val <- 0
      }
    } else {
      x_pos <- x_pos_list[i]
      hjust_val <- ifelse(x_pos == Inf, 1, 0)
    }
    
    GGPLOTS[[i]] <- ggplot(coeffs_df, aes(x = PermutedCoeffs)) +
      geom_histogram(fill = color_scatter[i], bins = 50, color = color_line[i]) +
      geom_vline(xintercept = observed_coeff, color = "black", size = 1) +
      annotate("text", x = x_pos, y = Inf, label = significance_label, hjust = hjust_val, vjust = 1, size = signif_text_size, color = "black") +
      theme_custom() +
      theme(legend.position = "none",
            axis.title.y = element_blank(),
            axis.text.y = element_blank(),
            axis.ticks.y = element_blank(),
            axis.title.x = element_blank(),
            axis.text.x = element_blank(),
            axis.ticks.x = element_blank(),
            axis.line = element_blank(),
            plot.background = element_rect(fill = "transparent", color = NA),
            panel.background = element_rect(fill = "transparent", color = NA))
  }
  
  print(p_values)
  return(list(GGPLOTS = GGPLOTS, observed_coeffs = observed_coeffs, p_values = p_values))
}