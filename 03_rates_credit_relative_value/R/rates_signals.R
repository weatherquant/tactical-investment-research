# Paper 3: Treasury ETF relative-value signal decomposition
# Uses the frozen investable ETF spread architecture in rates_rv.R.

lag_vec <- function(x, k = 1L) c(rep(NA_real_, k), head(x, -k))

add_rates_signal_decomposition <- function(panel) {
  x <- panel[order(panel$Date), ]

  # 21-trading-day transitions in observed Treasury curve states.
  x$Slope30_5_Change21 <- x$Slope_30_5 - lag_vec(x$Slope_30_5, 21L)
  x$Slope10_2_Change21 <- x$Slope_10_2 - lag_vec(x$Slope_10_2, 21L)
  x$Butterfly_Change21 <- x$Butterfly_2_10_30 - lag_vec(x$Butterfly_2_10_30, 21L)

  # Rolling realised volatility of the executable ETFs, known at t.
  rv <- function(r, window = 63L, min_obs = 40L) {
    out <- rep(NA_real_, length(r))
    for (i in seq_along(r)) {
      y <- r[max(1L, i-window+1L):i]
      y <- y[is.finite(y)]
      if (length(y) >= min_obs) out[i] <- stats::sd(y) * sqrt(252)
    }
    out
  }
  x$TLT_Vol63 <- rv(x$TLT)
  x$IEF_Vol63 <- rv(x$IEF)

  # One predefined z-score scheme, no horizon tuning.
  x$Z_Slope30_5_Level <- rolling_z(x$Slope_30_5)
  x$Z_Slope10_2_Level <- rolling_z(x$Slope_10_2)
  x$Z_Slope30_5_Change <- rolling_z(x$Slope30_5_Change21)
  x$Z_Slope10_2_Change <- rolling_z(x$Slope10_2_Change21)
  x$Z_Butterfly_Level <- rolling_z(x$Butterfly_2_10_30)
  x$Z_Butterfly_Change <- rolling_z(x$Butterfly_Change21)
  x$Z_CarryProxy <- rolling_z(x$LongShortCarryProxy)
  x$Z_TLT_Vol <- rolling_z(x$TLT_Vol63)

  x
}

rates_signal_specifications <- function() {
  data.frame(
    Strategy = c(
      "TLT_IEF_SlopeLevel", "TLT_IEF_SlopeChangeContinuation",
      "TLT_IEF_SlopeChangeReversal", "TLT_IEF_CurvatureLevel",
      "TLT_IEF_CurvatureChangeContinuation", "TLT_IEF_CurvatureChangeReversal",
      "TLT_IEF_CarryProxy", "TLT_IEF_CarryLowVol",
      "IEF_SHY_SlopeLevel", "IEF_SHY_SlopeChangeContinuation",
      "IEF_SHY_SlopeChangeReversal"
    ),
    Pair = c(rep("TLT_IEF",8),rep("IEF_SHY",3)),
    SignalColumn = c(
      "Z_Slope30_5_Level","Z_Slope30_5_Change","Z_Slope30_5_Change",
      "Z_Butterfly_Level","Z_Butterfly_Change","Z_Butterfly_Change",
      "Z_CarryProxy","Z_CarryProxy",
      "Z_Slope10_2_Level","Z_Slope10_2_Change","Z_Slope10_2_Change"
    ),
    Sign = c(1,1,-1,1,1,-1,1,1,1,1,-1),
    VolFilter = c(rep(FALSE,7),TRUE,rep(FALSE,3)),
    stringsAsFactors = FALSE
  )
}
