format_p_value <- function(p_val) {
  if (p_val < 0.001) {
    "p < 0.001"
  } else if (p_val < 0.01) {
    "p < 0.01"
  } else if (p_val < 0.05) {
    "p < 0.05"
  } else {
    paste("p =", round(p_val, 2))
  }
}