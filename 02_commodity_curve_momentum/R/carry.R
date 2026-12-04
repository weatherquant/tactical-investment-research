make_front_curve_wide <- function(panel) {
  x <- panel[panel$Contract %in% c(1L,2L,3L), c("Date","Symbol","Contract","Settlement")]
  wide <- reshape(x, idvar=c("Date","Symbol"), timevar="Contract", direction="wide")
  names(wide) <- sub("Settlement\\.", "F", names(wide))
  wide[order(wide$Symbol, wide$Date),]
}

calculate_carry_signal <- function(panel) {
  x <- make_front_curve_wide(panel)
  if (!all(c("F1","F2") %in% names(x))) stop("Contracts 1 and 2 are required.")
  # Positive = backwardation/favourable long carry under this convention.
  x$Carry12 <- 12 * (log(x$F1) - log(x$F2))
  if ("F3" %in% names(x)) x$Carry23 <- 12 * (log(x$F2) - log(x$F3)) else x$Carry23 <- NA_real_
  x$CarryComposite <- rowMeans(cbind(x$Carry12, x$Carry23), na.rm=TRUE)
  x[, c("Date","Symbol","Carry12","Carry23","CarryComposite")]
}
