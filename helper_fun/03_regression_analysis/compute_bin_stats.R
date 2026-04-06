#' Compute Binned Statistics
#'
#' Bins a continuous variable and calculates the mean and standard error of a
#' corresponding y-variable for each bin.
#'
#' @param data A data frame.
#' @param x_var The name of the continuous variable to bin (string).
#' @param y_var The name of the variable to summarize (string).
#' @param bin_width The width of each bin.
#' @return A summarized data frame with bin midpoints, means, and standard errors.

compute_bin_stats <- function(data, x_var, y_var, bin_width) {
  data %>%
    mutate(bin = cut(!!sym(x_var), breaks = seq(min(!!sym(x_var), na.rm = TRUE), max(!!sym(x_var), na.rm = TRUE),
                                                by = bin_width), include.lowest = TRUE)) %>%
    group_by(bin) %>%
    summarise(bin_mid = mean(!!sym(x_var), na.rm = TRUE),
              y_mean = mean(!!sym(y_var), na.rm = TRUE),
              SEM = sd(!!sym(y_var), na.rm = TRUE) / sqrt(n())) %>%
    ungroup()
}