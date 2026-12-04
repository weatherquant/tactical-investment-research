lag_vec <- function(x, k) c(rep(NA_real_, k), head(x, -k))

calculate_momentum_signal <- function(panel, lookbacks=c(63L,126L,252L)) {
  x <- panel[panel$Contract == 1L, c("Date","Symbol","Settlement")]
  x <- x[order(x$Symbol,x$Date),]
  pieces <- lapply(split(x, x$Symbol), function(z) {
    p <- z$Settlement
    vals <- sapply(lookbacks, function(k) log(p / lag_vec(p,k)))
    if (is.null(dim(vals))) vals <- matrix(vals,ncol=1)
    colnames(vals) <- paste0("Mom",lookbacks)
    z <- cbind(z, vals)
    z$MomentumComposite <- rowMeans(vals, na.rm=TRUE)
    z$MomentumComposite[!is.finite(z$MomentumComposite)] <- NA_real_
    z
  })
  do.call(rbind,pieces)
}
