backtest_commodity_portfolio <- function(position_data, one_way_cost_bps=2) {
  pieces <- lapply(split(position_data,position_data$Symbol),function(z) {
    z <- z[order(z$Date),]
    # Yesterday's signal determines today's holding.
    z$HeldWeight <- c(0,head(z$Weight,-1))
    z$Turnover <- abs(z$HeldWeight-c(0,head(z$HeldWeight,-1)))
    z$GrossContribution <- z$HeldWeight*z$Return
    z$Cost <- z$Turnover*one_way_cost_bps/10000
    z$NetContribution <- z$GrossContribution-z$Cost
    z
  })
  detail <- do.call(rbind,pieces)
  dates <- split(detail,detail$Date)
  daily <- do.call(rbind,lapply(dates,function(d) data.frame(
    Date=d$Date[1], GrossReturn=sum(d$GrossContribution,na.rm=TRUE),
    Cost=sum(d$Cost,na.rm=TRUE), NetReturn=sum(d$NetContribution,na.rm=TRUE),
    GrossExposure=sum(abs(d$HeldWeight),na.rm=TRUE),
    NetExposure=sum(d$HeldWeight,na.rm=TRUE), Turnover=sum(d$Turnover,na.rm=TRUE))))
  rownames(daily)<-NULL
  list(daily=daily,detail=detail)
}

performance_stats <- function(r, annualisation=252) {
  r <- r[is.finite(r)]; n <- length(r); wealth <- cumprod(1+r)
  ann_ret <- if(n) tail(wealth,1)^(annualisation/n)-1 else NA_real_
  ann_vol <- stats::sd(r)*sqrt(annualisation)
  dd <- wealth/cummax(wealth)-1
  data.frame(CAGR=ann_ret,AnnualisedVolatility=ann_vol,
             Sharpe=if(is.finite(ann_vol)&&ann_vol>0) mean(r)/stats::sd(r)*sqrt(annualisation) else NA_real_,
             MaximumDrawdown=min(dd,na.rm=TRUE),Observations=n)
}
