# Futures portfolio and tail-risk accounting for the frozen strategy family.

vx_strategy_names <- function() c("AlwaysShort","ContangoOnly","ScaledCarry","VRPProxy","CarryPlusVRP","CarryPlusVolRegime","CarryPlusCrashControl","CrashControlLongSwitch")

backtest_frozen_vx_strategy <- function(panel,strategy,one_way_cost_bps=2) {
  target <- panel[[paste0("Target_",strategy)]]
  applied <- vx_lag_strategy(target,1L)
  applied[!is.finite(applied)] <- 0

  # P&L is earned on the exposure selected on the prior date.
  gross <- applied*panel$FuturesReturn
  gross[!is.finite(gross)] <- 0

  # At date t, move from exposure held during t to the target for t+1.
  roll <- panel$RollDay & is.finite(panel$FuturesReturn)
  turnover <- ifelse(roll,abs(applied)+abs(target),abs(target-applied))
  turnover[!is.finite(turnover)] <- 0
  cost <- turnover*one_way_cost_bps/10000

  # Common analysis start: once the volatility target is first available.
  eligible <- seq_along(panel$Date)>=which(is.finite(panel$RiskScale))[1]
  net <- gross-cost
  gross[!eligible] <- NA_real_; net[!eligible] <- NA_real_; cost[!eligible] <- NA_real_; turnover[!eligible] <- NA_real_

  data.frame(Date=panel$Date,Strategy=strategy,Signal=panel[[paste0("Signal_",strategy)]],RiskScale=panel$RiskScale,
             AppliedExposure=applied,TargetExposure=target,RollDay=roll,FuturesReturn=panel$FuturesReturn,
             GrossReturn=gross,Turnover=turnover,Cost=cost,NetReturn=net,stringsAsFactors=FALSE)
}

vx_max_drawdown_duration <- function(wealth) {
  underwater <- wealth<cummax(wealth)
  best<-0L;run<-0L
  for(v in underwater){if(isTRUE(v)){run<-run+1L;best<-max(best,run)}else run<-0L}
  best
}

vx_tail_stats <- function(r,dates) {
  ok<-is.finite(r);r<-r[ok];dates<-dates[ok];n<-length(r)
  wealth<-cumprod(1+r);dd<-wealth/cummax(wealth)-1
  downside<-sqrt(mean(pmin(r,0)^2))*sqrt(252)
  q05<-as.numeric(stats::quantile(r,0.05,names=FALSE,type=7));es<-mean(r[r<=q05])
  s<-stats::sd(r);skew<-if(s>0)mean((r-mean(r))^3)/s^3 else NA_real_;exkurt<-if(s>0)mean((r-mean(r))^4)/s^4-3 else NA_real_
  month<-format(dates,"%Y-%m");monthly<-tapply(r,month,function(z)prod(1+z)-1)
  data.frame(
    CAGR=tail(wealth,1)^(252/n)-1,
    AnnualisedVolatility=s*sqrt(252),
    Sharpe=if(s>0)mean(r)/s*sqrt(252) else NA_real_,
    Sortino=if(downside>0)mean(r)*252/downside else NA_real_,
    MaximumDrawdown=min(dd),
    Skewness=skew,
    ExcessKurtosis=exkurt,
    VaR95=q05,
    ExpectedShortfall95=es,
    WorstDay=min(r),
    WorstMonth=min(monthly,na.rm=TRUE),
    MaxDrawdownDurationDays=vx_max_drawdown_duration(wealth),
    Observations=n
  )
}

compare_frozen_vx_strategies <- function(vx_engine,target_vol=0.10,max_abs_exposure=1,one_way_cost_bps=2) {
  panel<-add_frozen_volatility_signals(vx_engine$pnl,target_vol,max_abs_exposure)
  results<-list();rows<-list()
  for(n in vx_strategy_names()) {
    b<-backtest_frozen_vx_strategy(panel,n,one_way_cost_bps)
    p<-vx_tail_stats(b$NetReturn,b$Date)
    p$Strategy<-n
    p$AverageAbsExposure<-mean(abs(b$AppliedExposure),na.rm=TRUE)
    p$AverageTurnover<-mean(b$Turnover,na.rm=TRUE)
    p$AnnualisedCost<-mean(b$Cost,na.rm=TRUE)*252
    p$PositiveDayRate<-mean(b$NetReturn>0,na.rm=TRUE)
    rows[[n]]<-p;results[[n]]<-b
  }
  tab<-do.call(rbind,rows);rownames(tab)<-NULL
  tab<-tab[,c("Strategy","CAGR","AnnualisedVolatility","Sharpe","Sortino","MaximumDrawdown","Skewness","ExcessKurtosis","VaR95","ExpectedShortfall95","WorstDay","WorstMonth","MaxDrawdownDurationDays","AverageAbsExposure","AverageTurnover","AnnualisedCost","PositiveDayRate","Observations")]
  list(panel=panel,performance=tab,results=results,assumptions=list(target_vol=target_vol,max_abs_exposure=max_abs_exposure,one_way_cost_bps=one_way_cost_bps,vol_window=21L,carry_full_scale=0.10,signal_lag_days=1L))
}
