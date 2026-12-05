rolling_sd <- function(x, w, minobs) {
  o <- rep(NA_real_, length(x))
  for (i in seq_along(x)) {
    y <- x[max(1, i - w + 1):i]
    y <- y[is.finite(y)]
    if (length(y) >= minobs)
      o[i] <- sd(y)
  }
  o
}
build_volatility_features <- function(indices, equity, curve) {
  iw <- reshape(indices,
                idvar = "Date",
                timevar = "Index",
                direction = "wide")
  names(iw) <- sub("Value\\.", "", names(iw))
  eq <- equity[order(equity$Date), ]
  eq$Return <- c(NA_real_, diff(log(eq$Adjusted)))
  eq$RV21 <- rolling_sd(eq$Return, 21, 15) * sqrt(252) * 100
  f1 <- curve[curve$Contract == 1, c("Date", "Settlement", "DTE")]
  names(f1)[2:3] <- c("F1", "F1_DTE")
  f2 <- curve[curve$Contract == 2, c("Date", "Settlement", "DTE")]
  names(f2)[2:3] <- c("F2", "F2_DTE")
  x <- Reduce(function(a, b)
    merge(a, b, by = "Date", all = FALSE),
    list(iw, eq[, c("Date", "Return", "RV21")], f1, f2))
  x$FrontBasis <- (x$F1 - x$VIX) / x$VIX
  x$CurveSlope <- (x$F2 - x$F1) / x$F1
  x$VRPProxy = x$VIX^2 - x$RV21^2
  x$FrontCurveComplete <-
    is.finite(x$F1_DTE) &
    x$F1_DTE >= 0 &
    x$F1_DTE <= 40
  
  x$SecondCurveComplete <-
    is.finite(x$F2_DTE) &
    x$F2_DTE > x$F1_DTE &
    x$F2_DTE <= 80
  
  x$CurveComplete <-
    x$FrontCurveComplete &
    x$SecondCurveComplete
  
  x$FrontBasis[!x$CurveComplete] <-
    NA_real_
  
  x$CurveSlope[!x$CurveComplete] <-
    NA_real_
  x[order(x$Date), ]
}
