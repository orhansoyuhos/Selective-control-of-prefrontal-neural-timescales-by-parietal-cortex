#' Convert P-value to Significance Label
#'
#' Converts a numeric p-value into a conventional significance label
#' (e.g., "***", "**", "*", "ns").
#'
#' @param p A numeric p-value.
#' @return A character string representing the significance level.

pvalue_to_label <- function(p) {
  if (is.na(p)) {
    return("ns")
  } else if (p < 0.001) {
    return("***")
  } else if (p < 0.01) {
    return("**")
  } else if (p < 0.05) {
    return("*")
  } else {
    return("ns")
  }
}