#' Remove Outliers from a Data Frame
#'
#' Filters a data frame to remove rows where a specified variable's values
#' are outliers, based on the interquartile range (IQR) method.
#'
#' @param data A data frame.
#' @param variable The name of the variable (string) to check for outliers.
#' @param multiplier The IQR multiplier to use for defining outlier bounds. Defaults to 1.5.
#' @return A data frame with outliers removed.

remove_outliers <- function(data, variable, multiplier = 1.5) {
  Q1 <- quantile(data[[variable]], 0.25, na.rm = TRUE)
  Q3 <- quantile(data[[variable]], 0.75, na.rm = TRUE)
  IQR <- Q3 - Q1
  
  data_filtered <- data[!(data[[variable]] < (Q1 - multiplier * IQR) | data[[variable]] > (Q3 + multiplier * IQR)), ]
  return(data_filtered)
}