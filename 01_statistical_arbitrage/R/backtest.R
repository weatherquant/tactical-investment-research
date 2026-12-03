# =============================================================================
# STATISTICAL ARBITRAGE BACKTEST
# =============================================================================


backtest_pair <- function(prices,
                          alpha,
                          beta,
                          z_window = 60L,
                          entry_z = 2,
                          exit_z = 0.5,
                          stop_z = 4,
                          max_holding_days = 40L,
                          one_way_cost_bps = 5) {
  
  if (NCOL(prices) != 2L) {
    stop(
      "backtest_pair() requires exactly two price series."
    )
  }
  
  # ---------------------------------------------------------------------------
  # Log prices
  # ---------------------------------------------------------------------------
  
  y <-
    log(
      as.numeric(prices[, 1])
    )
  
  x <-
    log(
      as.numeric(prices[, 2])
    )
  
  alpha <-
    as.numeric(alpha)
  
  beta <-
    as.numeric(beta)
  
  # ---------------------------------------------------------------------------
  # Relative-value spread
  # ---------------------------------------------------------------------------
  
  spread <-
    y -
    alpha -
    beta * x
  
  # ---------------------------------------------------------------------------
  # Standardised signal
  # ---------------------------------------------------------------------------
  
  z <-
    rolling_zscore(
      spread,
      window = z_window
    )
  
  # ---------------------------------------------------------------------------
  # Trading position
  # ---------------------------------------------------------------------------
  
  position <-
    generate_positions(
      z = z,
      entry_z = entry_z,
      exit_z = exit_z,
      stop_z = stop_z,
      max_holding_days = max_holding_days
    )
  
  # ---------------------------------------------------------------------------
  # Asset returns
  # ---------------------------------------------------------------------------
  
  return_y <-
    c(
      NA_real_,
      diff(y)
    )
  
  return_x <-
    c(
      NA_real_,
      diff(x)
    )
  
  # Hedge ratio known at t-1
  
  beta_lag <-
    c(
      NA_real_,
      head(beta, -1L)
    )
  
  # Position established using prior signal
  
  gross_return <-
    position *
    (
      return_y -
        beta_lag * return_x
    ) /
    (
      1 + abs(beta_lag)
    )
  
  # ---------------------------------------------------------------------------
  # Shared transaction-cost framework
  # ---------------------------------------------------------------------------
  
  costs <-
    apply_transaction_costs(
      gross_return = gross_return,
      position = position,
      one_way_cost_bps =
        one_way_cost_bps
    )
  
  # ---------------------------------------------------------------------------
  # Output
  # ---------------------------------------------------------------------------
  
  xts::xts(
    
    cbind(
      price_y =
        as.numeric(prices[, 1]),
      
      price_x =
        as.numeric(prices[, 2]),
      
      log_y =
        y,
      
      log_x =
        x,
      
      alpha =
        alpha,
      
      beta =
        beta,
      
      spread =
        spread,
      
      z =
        z,
      
      position =
        position,
      
      gross_return =
        costs$gross_return,
      
      turnover =
        costs$turnover,
      
      transaction_cost =
        costs$transaction_cost,
      
      net_return =
        costs$net_return
    ),
    
    order.by =
      zoo::index(prices)
  )
}