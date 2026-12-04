rolling_vol <- function(r, window = 63L, min_obs = 40L) {
  n <- length(r)
  out <- rep(NA_real_, n)
  for (i in seq_len(n)) {
    a <- max(1L, i - window + 1L)
    y <- r[a:i]
    y <- y[is.finite(y)]
    if (length(y) >= min_obs)
      out[i] <- stats::sd(y) * sqrt(252)
  }
  out
}

construct_positions <- function(signal_data,
                                panel,
                                universe,
                                target_gross_exposure = 1.00,
                                signal_cap = 2.00,
                                commodity_cap = 0.20,
                                sector_cap = 0.40,
                                agreement_filter = FALSE) {
  prices <-
    panel[panel$Contract == 1L, c("Date", "Symbol", "Settlement")]
  
  x <-
    merge(signal_data,
          prices,
          by = c("Date", "Symbol"),
          all = FALSE)
  
  pieces <-
    lapply(split(x, x$Symbol), function(z) {
      z <-
        z[order(z$Date), ]
      
      z$Return <-
        c(NA_real_, diff(log(z$Settlement)))
      
      z$Vol <-
        rolling_vol(z$Return)
      
      signal <-
        pmax(-signal_cap, pmin(signal_cap, z$CombinedSignal))
      
      if (agreement_filter) {
        signal[is.na(z$Agreement) |
                 !z$Agreement] <-
          0
      }
      
      z$ScaledSignal <-
        signal /
        z$Vol
      
      z$ScaledSignal[!is.finite(z$ScaledSignal)] <-
        0
      
      z
    })
  
  x <-
    do.call(rbind, pieces)
  
  x <-
    merge(x,
          universe[, c("symbol", "sector")],
          by.x = "Symbol",
          by.y = "symbol",
          all.x = TRUE)
  
  daily_positions <-
    lapply(split(x, x$Date), function(d) {
      # ---------------------------------------------------------------
      # Cross-sectional neutrality
      #
      # Remove the daily mean scaled signal so the commodity portfolio
      # is not accidentally an outright commodity-direction strategy.
      # ---------------------------------------------------------------
      
      active <-
        is.finite(d$ScaledSignal) &
        d$ScaledSignal != 0
      
      d$RawWeight <-
        0
      
      if (sum(active) >= 2L) {
        neutral_signal <-
          d$ScaledSignal[active] -
          mean(d$ScaledSignal[active])
        
        d$RawWeight[active] <-
          neutral_signal
      }
      
      gross <-
        sum(abs(d$RawWeight), na.rm = TRUE)
      
      if (is.finite(gross) &&
          gross > 0) {
        d$Weight <-
          target_gross_exposure *
          d$RawWeight /
          gross
        
      } else {
        d$Weight <-
          0
      }
      
      # Individual commodity cap.
      
      d$Weight <-
        pmax(-commodity_cap, pmin(commodity_cap, d$Weight))
      
      # Sector gross-exposure cap.
      
      for (sector_name in unique(d$sector)) {
        sector_rows <-
          which(d$sector ==
                  sector_name)
        
        sector_gross <-
          sum(abs(d$Weight[sector_rows]), na.rm = TRUE)
        
        if (is.finite(sector_gross) &&
            sector_gross >
            sector_cap) {
          d$Weight[sector_rows] <-
            d$Weight[sector_rows] *
            sector_cap /
            sector_gross
        }
      }
      
      # Re-neutralise after commodity and sector caps.
      
      active_weights <-
        is.finite(d$Weight) &
        d$Weight != 0
      
      if (sum(active_weights) >= 2L) {
        d$Weight[active_weights] <-
          d$Weight[active_weights] -
          mean(d$Weight[active_weights])
      }
      
      final_gross <-
        sum(abs(d$Weight), na.rm = TRUE)
      
      if (is.finite(final_gross) &&
          final_gross > 0) {
        d$Weight <-
          target_gross_exposure *
          d$Weight /
          final_gross
      }
      
      d
    })
  
  positions <-
    do.call(rbind, daily_positions)
  
  rownames(positions) <-
    NULL
  
  positions
}
