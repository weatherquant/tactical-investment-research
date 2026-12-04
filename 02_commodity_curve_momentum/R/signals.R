rolling_z <- function(x, window = 252L, min_obs = 126L) {
  n <- length(x)
  out <- rep(NA_real_, n)
  for (i in seq_len(n)) {
    a <- max(1L, i - window + 1L)
    y <- x[a:i]
    y <- y[is.finite(y)]
    if (length(y) >= min_obs) {
      s <- stats::sd(y)
      if (is.finite(s) && s > 0)
        out[i] <- (x[i] - mean(y)) / s
    }
  }
  out
}

combine_signals <- function(carry_data,
                            momentum_data,
                            curve_data,
                            z_window = 252L,
                            min_obs = 126L) {
  x <- merge(carry_data,
             momentum_data[, c("Date", "Symbol", "MomentumComposite")],
             by = c("Date", "Symbol"),
             all = FALSE)
  x <- merge(x,
             curve_data[, c("Date", "Symbol", "CurveMomentum")],
             by = c("Date", "Symbol"),
             all = FALSE)
  pieces <- lapply(split(x, x$Symbol), function(z) {
    z <- z[order(z$Date), ]
    z$CarryZ <- rolling_z(z$CarryComposite, z_window, min_obs)
    z$MomentumZ <- rolling_z(z$MomentumComposite, z_window, min_obs)
    z$CurveMomentumZ <- rolling_z(z$CurveMomentum, z_window, min_obs)
    z$CombinedSignal <- rowMeans(cbind(z$CarryZ, z$MomentumZ, z$CurveMomentumZ), na.rm =
                                   TRUE)
    z$CombinedSignal[!is.finite(z$CombinedSignal)] <- NA_real_
    z$Agreement <- sign(z$CarryZ) == sign(z$MomentumZ)
    z
  })
  do.call(rbind, pieces)
}

select_strategy_signal <- function(signal_data,
                                   strategy = c("carry",
                                                "momentum",
                                                "curve_momentum",
                                                "curve_reversal",
                                                "carry_curve_reversal",
                                                "carry_curve_reversal_momentum",
                                                "combined")) {
  strategy <-
    match.arg(strategy)
  
  x <-
    signal_data
  
  x$CombinedSignal <-
    switch(
      strategy,
      
      carry =
        x$CarryZ,
      
      momentum =
        x$MomentumZ,
      
      curve_momentum =
        x$CurveMomentumZ,
      
      curve_reversal =
        -x$CurveMomentumZ,
      
      carry_curve_reversal =
        rowMeans(cbind(x$CarryZ, -x$CurveMomentumZ), na.rm = TRUE),
      
      carry_curve_reversal_momentum =
        rowMeans(cbind(
          x$CarryZ, -x$CurveMomentumZ, x$MomentumZ
        ), na.rm = TRUE),
      
      combined =
        x$CombinedSignal
    )
  
  x
}