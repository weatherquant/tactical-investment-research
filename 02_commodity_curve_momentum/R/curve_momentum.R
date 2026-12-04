calculate_curve_momentum <- function(carry_data, lookback=63L) {
  pieces <- lapply(split(carry_data, carry_data$Symbol), function(z) {
    z <- z[order(z$Date),]
    z$CurveMomentum <- z$CarryComposite - lag_vec(z$CarryComposite, lookback)
    z
  })
  do.call(rbind,pieces)
}
