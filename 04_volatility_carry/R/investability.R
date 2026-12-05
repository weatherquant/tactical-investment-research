write_volatility_investability <- function(indices,equity,futures,curve,config=volatility_config) {
  coverage<-rbind(
    do.call(rbind,lapply(split(indices,indices$Index),function(x)data.frame(Dataset=x$Index[1],FirstDate=min(x$Date),LastDate=max(x$Date),Observations=nrow(x),Tradable=FALSE))),
    data.frame(Dataset=config$equity_symbol,FirstDate=min(equity$Date),LastDate=max(equity$Date),Observations=nrow(equity),Tradable=TRUE),
    data.frame(Dataset="VX contract settlements",FirstDate=if(nrow(futures))min(futures$TradeDate) else as.Date(NA),LastDate=if(nrow(futures))max(futures$TradeDate) else as.Date(NA),Observations=nrow(futures),Tradable=TRUE)
  )
  utils::write.csv(coverage,file.path(config$paths$tables,"data_coverage.csv"),row.names=FALSE)
  if(nrow(curve)){q<-aggregate(cbind(Settlement,DTE)~Contract,curve,function(v)c(Min=min(v),Median=median(v),Max=max(v)));utils::write.csv(q,file.path(config$paths$tables,"futures_curve_coverage.csv"),row.names=FALSE)}
  coverage
}
