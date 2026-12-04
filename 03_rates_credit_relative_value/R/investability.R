make_investability_report <- function(data, config=rates_credit_config) {
  rows <- lapply(config$etfs,function(s) {
    x <- data$etf[data$etf$Symbol==s,]
    data.frame(Symbol=s,FirstDate=min(x$Date),LastDate=max(x$Date),Observations=nrow(x),CurrentDuration=unname(config$current_duration[s]),OneWayCostBps=unname(config$one_way_cost_bps[s]),Role=switch(s,SHY="Short Treasury",IEF="Intermediate Treasury",TLT="Long Treasury",LQD="Investment-grade credit",HYG="High-yield credit"))
  })
  out <- do.call(rbind,rows); utils::write.csv(out,file.path(config$paths$tables,"investability_report.csv"),row.names=FALSE); out
}
