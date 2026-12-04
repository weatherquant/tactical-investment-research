performance_stats <- function(r){r<-r[is.finite(r)];w<-cumprod(1+r);v<-sd(r)*sqrt(252);dd<-w/cummax(w)-1;data.frame(CAGR=tail(w,1)^(252/length(r))-1,AnnualisedVolatility=v,Sharpe=mean(r)/sd(r)*sqrt(252),MaximumDrawdown=min(dd),Observations=length(r))}

backtest_rates_pair <- function(panel,pair=c("TLT_IEF","IEF_SHY"),direction=c("level","reversal"),one_way_bps=1,signal_cap=2){
  pair<-match.arg(pair);direction<-match.arg(direction)
  sig<-panel[[paste0("Signal_",pair)]]; if(direction=="reversal")sig<--sig
  sig<-pmax(-signal_cap,pmin(signal_cap,sig))/signal_cap
  position<-lag_vec(sig,1L)
  ret<-panel[[paste0("Ret_",pair)]]
  turnover<-abs(position-lag_vec(position,1L));turnover[!is.finite(turnover)]<-0
  net<-position*ret-turnover*one_way_bps/10000
  out<-data.frame(Date=panel$Date,Signal=sig,Position=position,GrossReturn=position*ret,Turnover=turnover,Cost=turnover*one_way_bps/10000,NetReturn=net)
  list(daily=out,performance=performance_stats(out$NetReturn))
}

compare_rates_strategies <- function(panel){
  specs<-expand.grid(Pair=c("TLT_IEF","IEF_SHY"),Direction=c("level","reversal"),stringsAsFactors=FALSE)
  res<-list();tab<-list()
  for(i in seq_len(nrow(specs))){n<-paste(specs$Pair[i],specs$Direction[i],sep="_");b<-backtest_rates_pair(panel,specs$Pair[i],specs$Direction[i]);s<-b$performance;s$Strategy<-n;s$AverageTurnover<-mean(b$daily$Turnover,na.rm=TRUE);tab[[n]]<-s;res[[n]]<-b}
  p<-do.call(rbind,tab);rownames(p)<-NULL;p<-p[,c("Strategy","CAGR","AnnualisedVolatility","Sharpe","MaximumDrawdown","AverageTurnover","Observations")]
  list(performance=p,results=res)
}
