# =============================================================================
# TRANSACTION COST MODEL
# Tactical Investment Research
#
# Common trading-cost infrastructure for all strategies.
# =============================================================================


calculate_turnover <- function(position) {
  
  position <- as.numeric(position)
  
  if (length(position) == 0L) {
    return(numeric())
  }
  
  c(0, abs(diff(position)))
}


calculate_transaction_cost <- function(turnover,
                                       one_way_cost_bps = 5) {
  
  turnover <- as.numeric(turnover)
  
  cost_rate <- one_way_cost_bps / 10000
  
  turnover * cost_rate
}


apply_transaction_costs <- function(gross_return,
                                    position,
                                    one_way_cost_bps = 5) {
  
  gross_return <- as.numeric(gross_return)
  
  position <- as.numeric(position)
  
  if (length(gross_return) != length(position)) {
    
    stop(
      "gross_return and position must have equal length."
    )
  }
  
  turnover <-
    calculate_turnover(position)
  
  transaction_cost <-
    calculate_transaction_cost(
      turnover,
      one_way_cost_bps
    )
  
  net_return <-
    gross_return - transaction_cost
  
  data.frame(
    
    gross_return =
      gross_return,
    
    position =
      position,
    
    turnover =
      turnover,
    
    transaction_cost =
      transaction_cost,
    
    net_return =
      net_return
  )
}