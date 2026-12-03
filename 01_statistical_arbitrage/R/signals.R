# =============================================================================
# SIGNAL GENERATION
# Adaptive Statistical Arbitrage
# =============================================================================


rolling_zscore <- function(spread,
                           window = 60L) {
  
  spread <-
    as.numeric(spread)
  
  rolling_mean <-
    zoo::rollapplyr(
      spread,
      width = window,
      FUN = mean,
      fill = NA
    )
  
  rolling_sd <-
    zoo::rollapplyr(
      spread,
      width = window,
      FUN = stats::sd,
      fill = NA
    )
  
  z <-
    (spread - rolling_mean) /
    rolling_sd
  
  z[!is.finite(z)] <- NA_real_
  
  z
}


# -----------------------------------------------------------------------------
# Position-generation state machine
#
# position:
#
#  1 = long spread
# -1 = short spread
#  0 = flat
#
# Signals are evaluated using the PRIOR observation.
# -----------------------------------------------------------------------------

generate_positions <- function(z,
                               entry_z = 2,
                               exit_z = 0.5,
                               stop_z = 4,
                               max_holding_days = 40L) {
  
  z <- as.numeric(z)
  
  n <- length(z)
  
  position <-
    rep(0, n)
  
  holding_age <- 0L
  
  if (n < 2L) {
    return(position)
  }
  
  for (t in 2:n) {
    
    signal <-
      z[t - 1L]
    
    previous_position <-
      position[t - 1L]
    
    if (!is.finite(signal)) {
      
      position[t] <- 0
      
      holding_age <- 0L
      
      next
    }
    
    # -------------------------------------------------------------------------
    # Flat
    # -------------------------------------------------------------------------
    
    if (previous_position == 0) {
      
      if (signal >= entry_z) {
        
        # Spread considered expensive
        
        position[t] <- -1
        
      } else if (signal <= -entry_z) {
        
        # Spread considered cheap
        
        position[t] <- 1
        
      } else {
        
        position[t] <- 0
      }
      
      holding_age <-
        ifelse(
          position[t] == 0,
          0L,
          1L
        )
      
      next
    }
    
    # -------------------------------------------------------------------------
    # Existing position
    # -------------------------------------------------------------------------
    
    holding_age <-
      holding_age + 1L
    
    equilibrium_exit <-
      abs(signal) <= exit_z
    
    statistical_stop <-
      abs(signal) >= stop_z
    
    time_stop <-
      holding_age > max_holding_days
    
    if (
      equilibrium_exit ||
      statistical_stop ||
      time_stop
    ) {
      
      position[t] <- 0
      
      holding_age <- 0L
      
    } else {
      
      position[t] <-
        previous_position
    }
  }
  
  position
}