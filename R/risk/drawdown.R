# =============================================================================
# DRAWDOWN ANALYTICS
# Tactical Investment Research
# =============================================================================


wealth_index <- function(returns,
                         initial_value = 1) {
  
  r <- as.numeric(returns)
  
  r[is.na(r)] <- 0
  
  initial_value * cumprod(1 + r)
}


drawdown_series <- function(returns) {
  
  wealth <-
    wealth_index(returns)
  
  running_peak <-
    cummax(wealth)
  
  wealth / running_peak - 1
}


maximum_drawdown <- function(returns) {
  
  dd <-
    drawdown_series(returns)
  
  min(dd, na.rm = TRUE)
}