# Leg-level, gross-normalised implementation with one-day signal lag.

pair_leg_columns <- function(pair) {
  if (pair == "TLT_IEF") return(c("Weight_TLT","Weight_IEF_Hedge","TLT","IEF"))
  if (pair == "IEF_SHY") return(c("Weight_IEF","Weight_SHY_Hedge","IEF","SHY"))
  stop("Unknown pair: ", pair)
}

backtest_rates_spec <- function(panel, spec, costs = c(SHY=1,IEF=1,TLT=1)) {
  pair <- spec$Pair; cols <- pair_leg_columns(pair)
  signal <- spec$Sign * panel[[spec$SignalColumn]]
  signal <- pmax(-2, pmin(2, signal)) / 2

  # Pre-defined low-vol conditioning: carry trades only when TLT vol z <= 1.
  if (isTRUE(spec$VolFilter)) signal[!is.finite(panel$Z_TLT_Vol) | panel$Z_TLT_Vol > 1] <- 0

  position <- lag_vec(signal,1L)
  w1 <- position * panel[[cols[1]]]
  w2 <- position * panel[[cols[2]]]

  # Trade today's target weights from yesterday's held weights.
  prev1 <- lag_vec(w1,1L); prev2 <- lag_vec(w2,1L)
  trade1 <- abs(w1-prev1); trade2 <- abs(w2-prev2)
  trade1[!is.finite(trade1)] <- 0; trade2[!is.finite(trade2)] <- 0
  c1 <- costs[[cols[3]]] / 10000; c2 <- costs[[cols[4]]] / 10000
  cost <- trade1*c1 + trade2*c2

  gross_ret <- w1*panel[[cols[3]]] + w2*panel[[cols[4]]]
  net_ret <- gross_ret-cost
  data.frame(Date=panel$Date,Strategy=spec$Strategy,Signal=signal,Position=position,
             Leg1Weight=w1,Leg2Weight=w2,GrossExposure=abs(w1)+abs(w2),
             GrossReturn=gross_ret,Turnover=trade1+trade2,Cost=cost,NetReturn=net_ret)
}

perf_stats <- function(r) {
  r <- r[is.finite(r)]; n <- length(r); wealth <- cumprod(1+r)
  v <- stats::sd(r)*sqrt(252); dd <- wealth/cummax(wealth)-1
  data.frame(CAGR=tail(wealth,1)^(252/n)-1,AnnualisedVolatility=v,
             Sharpe=if(stats::sd(r)>0) mean(r)/stats::sd(r)*sqrt(252) else NA_real_,
             MaximumDrawdown=min(dd,na.rm=TRUE),Observations=n)
}

compare_rates_signal_decomposition <- function(panel, costs=c(SHY=1,IEF=1,TLT=1)) {
  x <- add_rates_signal_decomposition(panel)
  specs <- rates_signal_specifications(); results <- list(); rows <- list()
  for (i in seq_len(nrow(specs))) {
    b <- backtest_rates_spec(x,specs[i,],costs)
    p <- perf_stats(b$NetReturn); p$Strategy <- specs$Strategy[i]
    p$AverageTurnover <- mean(b$Turnover,na.rm=TRUE)
    p$AverageGrossExposure <- mean(b$GrossExposure,na.rm=TRUE)
    rows[[i]] <- p; results[[specs$Strategy[i]]] <- b
  }
  tab <- do.call(rbind,rows); rownames(tab)<-NULL
  tab <- tab[,c("Strategy","CAGR","AnnualisedVolatility","Sharpe","MaximumDrawdown","AverageTurnover","AverageGrossExposure","Observations")]
  list(panel=x,performance=tab,results=results,specifications=specs)
}
