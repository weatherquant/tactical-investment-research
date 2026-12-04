make_curve_features <- function(treasury) {
  x <- treasury[order(treasury$Date),]
  x$Slope_10_2 <- x$DGS10-x$DGS2
  x$Slope_30_5 <- x$DGS30-x$DGS5
  x$Butterfly_2_10_30 <- 2*x$DGS10-x$DGS2-x$DGS30
  x$LongShortCarryProxy <- x$DGS30-x$DGS10
  x
}
