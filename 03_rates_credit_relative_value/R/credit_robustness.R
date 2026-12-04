# =============================================================================
# PAPER 3 FINAL CREDIT ROBUSTNESS TESTS
# Retained strategy: LQD / IEF, IG value plus spread improvement
# =============================================================================

credit_robustness_stats <- function(r) {
  r <- r[is.finite(r)]
  if (!length(r)) return(data.frame(CAGR=NA_real_,AnnualisedVolatility=NA_real_,Sharpe=NA_real_,MaximumDrawdown=NA_real_,Observations=0L))
  wealth <- cumprod(1+r)
  vol <- stats::sd(r)*sqrt(252)
  dd <- wealth/cummax(wealth)-1
  data.frame(
    CAGR=tail(wealth,1)^(252/length(r))-1,
    AnnualisedVolatility=vol,
    Sharpe=if(stats::sd(r)>0) mean(r)/stats::sd(r)*sqrt(252) else NA_real_,
    MaximumDrawdown=min(dd,na.rm=TRUE),
    Observations=length(r)
  )
}

credit_lag <- function(x,k=1L) c(rep(NA_real_,k),head(x,-k))

hold_monthly_signal <- function(signal, dates) {
  month <- format(dates,"%Y-%m")
  out <- rep(NA_real_,length(signal)); active <- NA_real_; previous <- NA_character_
  for(i in seq_along(signal)) {
    if(is.na(previous) || month[i] != previous) {
      if(is.finite(signal[i])) active <- signal[i]
      previous <- month[i]
    }
    out[i] <- active
  }
  out
}

rebuild_ig_robustness_path <- function(panel, monthly_signal=FALSE,
                                       lqd_cost_bps=2, ief_cost_bps=1) {
  signal <- pmax(-2,pmin(2,panel$Z_IG_ValueImprovement))/2
  if(monthly_signal) signal <- hold_monthly_signal(signal,panel$Date)
  position <- credit_lag(signal,1L)
  w_lqd <- position*panel$W_LQD
  w_ief <- position*panel$W_IEF_Hedge
  trade_lqd <- abs(w_lqd-credit_lag(w_lqd,1L))
  trade_ief <- abs(w_ief-credit_lag(w_ief,1L))
  trade_lqd[!is.finite(trade_lqd)] <- 0
  trade_ief[!is.finite(trade_ief)] <- 0
  cost <- trade_lqd*lqd_cost_bps/10000 + trade_ief*ief_cost_bps/10000
  gross <- w_lqd*panel$LQD + w_ief*panel$IEF
  data.frame(Date=panel$Date,Signal=signal,Position=position,
             LQDWeight=w_lqd,IEFWeight=w_ief,
             GrossExposure=abs(w_lqd)+abs(w_ief),
             Turnover=trade_lqd+trade_ief,Cost=cost,
             GrossReturn=gross,NetReturn=gross-cost)
}

calendar_year_stats <- function(daily) {
  daily$Year <- format(daily$Date,"%Y")
  rows <- lapply(split(daily,daily$Year),function(x) {
    s <- credit_robustness_stats(x$NetReturn)
    data.frame(Year=x$Year[1],CAGR=s$CAGR,AnnualisedVolatility=s$AnnualisedVolatility,
               Sharpe=s$Sharpe,MaximumDrawdown=s$MaximumDrawdown,
               AverageTurnover=mean(x$Turnover,na.rm=TRUE),Observations=nrow(x))
  })
  do.call(rbind,rows)
}

leave_one_quarter_out <- function(daily) {
  quarter <- paste0(format(daily$Date,"%Y"),"-Q",ceiling(as.integer(format(daily$Date,"%m"))/3))
  qs <- unique(quarter)
  rows <- lapply(qs,function(q) {
    x <- daily[quarter != q,]
    s <- credit_robustness_stats(x$NetReturn)
    data.frame(ExcludedQuarter=q,CAGR=s$CAGR,AnnualisedVolatility=s$AnnualisedVolatility,
               Sharpe=s$Sharpe,MaximumDrawdown=s$MaximumDrawdown,Observations=nrow(x))
  })
  do.call(rbind,rows)
}

run_credit_robustness <- function(credit_analysis,
                                  output_dir="03_rates_credit_relative_value/output/tables") {
  panel <- credit_analysis$panel
  baseline <- rebuild_ig_robustness_path(panel,FALSE,2,1)
  monthly <- rebuild_ig_robustness_path(panel,TRUE,2,1)
  double_cost <- rebuild_ig_robustness_path(panel,FALSE,4,2)
  monthly_double <- rebuild_ig_robustness_path(panel,TRUE,4,2)
  
  variants <- list(BaselineDaily=baseline,MonthlySignal=monthly,
                   DoubleCosts=double_cost,MonthlySignalDoubleCosts=monthly_double)
  summary <- do.call(rbind,lapply(names(variants),function(n) {
    x <- variants[[n]]; s <- credit_robustness_stats(x$NetReturn)
    data.frame(Variant=n,CAGR=s$CAGR,AnnualisedVolatility=s$AnnualisedVolatility,
               Sharpe=s$Sharpe,MaximumDrawdown=s$MaximumDrawdown,
               AverageTurnover=mean(x$Turnover,na.rm=TRUE),
               AverageGrossExposure=mean(x$GrossExposure,na.rm=TRUE),Observations=s$Observations)
  }))
  rownames(summary) <- NULL
  yearly <- calendar_year_stats(baseline)
  loqo <- leave_one_quarter_out(baseline)
  
  dir.create(output_dir,recursive=TRUE,showWarnings=FALSE)
  utils::write.csv(summary,file.path(output_dir,"ig_credit_robustness_summary.csv"),row.names=FALSE)
  utils::write.csv(yearly,file.path(output_dir,"ig_credit_calendar_year.csv"),row.names=FALSE)
  utils::write.csv(loqo,file.path(output_dir,"ig_credit_leave_one_quarter_out.csv"),row.names=FALSE)
  
  list(summary=summary,calendar_year=yearly,leave_one_quarter_out=loqo,variants=variants)
}
