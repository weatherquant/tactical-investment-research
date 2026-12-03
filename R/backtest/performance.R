# =============================================================================
# PERFORMANCE ANALYTICS
# Tactical Investment Research
#
# Shared performance functions used across all strategy research.
# =============================================================================


performance_summary <- function(returns,
                                annualisation = 252,
                                risk_free_rate = 0) {
  r <- as.numeric(stats::na.omit(returns))
  
  if (length(r) == 0L) {
    stop("No valid returns supplied to performance_summary().")
  }
  
  # ---------------------------------------------------------------------------
  # Wealth index
  # ---------------------------------------------------------------------------
  
  wealth <- cumprod(1 + r)
  
  # ---------------------------------------------------------------------------
  # Annualised return
  # ---------------------------------------------------------------------------
  
  years <- length(r) / annualisation
  
  cagr <- if (years > 0 && tail(wealth, 1) > 0) {
    tail(wealth, 1)^(1 / years) - 1
  } else {
    NA_real_
  }
  
  # ---------------------------------------------------------------------------
  # Volatility
  # ---------------------------------------------------------------------------
  
  annualised_volatility <-
    stats::sd(r, na.rm = TRUE) * sqrt(annualisation)
  
  # ---------------------------------------------------------------------------
  # Sharpe ratio
  # ---------------------------------------------------------------------------
  
  annualised_excess_return <-
    mean(r, na.rm = TRUE) * annualisation - risk_free_rate
  
  sharpe <- if (is.finite(annualised_volatility) &&
                annualised_volatility > 0) {
    annualised_excess_return / annualised_volatility
    
  } else {
    NA_real_
  }
  
  # ---------------------------------------------------------------------------
  # Sortino ratio
  # ---------------------------------------------------------------------------
  
  downside_returns <- pmin(r, 0)
  
  downside_volatility <-
    sqrt(mean(downside_returns^2, na.rm = TRUE)) *
    sqrt(annualisation)
  
  sortino <- if (is.finite(downside_volatility) &&
                 downside_volatility > 0) {
    annualised_excess_return / downside_volatility
    
  } else {
    NA_real_
  }
  
  # ---------------------------------------------------------------------------
  # Drawdown
  # ---------------------------------------------------------------------------
  
  running_peak <- cummax(wealth)
  
  drawdown <- wealth / running_peak - 1
  
  maximum_drawdown <-
    min(drawdown, na.rm = TRUE)
  
  # ---------------------------------------------------------------------------
  # Calmar ratio
  # ---------------------------------------------------------------------------
  
  calmar <- if (is.finite(maximum_drawdown) &&
                maximum_drawdown < 0) {
    cagr / abs(maximum_drawdown)
    
  } else {
    NA_real_
  }
  
  # ---------------------------------------------------------------------------
  # Distribution characteristics
  # ---------------------------------------------------------------------------
  
  centred_returns <- r - mean(r, na.rm = TRUE)
  
  sigma <- stats::sd(r, na.rm = TRUE)
  
  skewness <- if (is.finite(sigma) && sigma > 0) {
    mean(centred_returns^3, na.rm = TRUE) / sigma^3
    
  } else {
    NA_real_
  }
  
  positive_day_rate <-
    mean(r > 0, na.rm = TRUE)
  
  # ---------------------------------------------------------------------------
  # Output
  # ---------------------------------------------------------------------------
  
  data.frame(
    CAGR = cagr,
    
    AnnualisedVolatility =
      annualised_volatility,
    
    Sharpe =
      sharpe,
    
    Sortino =
      sortino,
    
    MaximumDrawdown =
      maximum_drawdown,
    
    Calmar =
      calmar,
    
    Skewness =
      skewness,
    
    PositiveDayRate =
      positive_day_rate,
    
    Observations =
      length(r),
    
    stringsAsFactors = FALSE
  )
}