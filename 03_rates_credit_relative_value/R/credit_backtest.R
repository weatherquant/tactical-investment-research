credit_specs <- function() data.frame(
  Strategy=c("HYG_LQD_HYValue","HYG_LQD_HYIGValue","HYG_LQD_HYImprovement","HYG_LQD_ValuePlusImprovement","LQD_IEF_IGValue","LQD_IEF_IGImprovement","LQD_IEF_ValuePlusImprovement"),
  Pair=c(rep("HYG_LQD",4),rep("LQD_IEF",3)),
  Signal=c("Z_HY_Value","Z_HYIG_Value","Z_HY_Improvement","Z_HY_ValueImprovement","Z_IG_Value","Z_IG_Improvement","Z_IG_ValueImprovement"),stringsAsFactors=FALSE)

credit_pair_cols <- function(pair) {
  if(pair=="HYG_LQD") return(c("W_HYG","W_LQD_Hedge","HYG","LQD"))
  if(pair=="LQD_IEF") return(c("W_LQD","W_IEF_Hedge","LQD","IEF"))
  stop("Unknown pair")
}

backtest_credit_spec <- function(x,spec,costs) {
  cols <- credit_pair_cols(spec$Pair); sig <- pmax(-2,pmin(2,x[[spec$Signal]]))/2
  pos <- lag_vec(sig,1L); w1 <- pos*x[[cols[1]]];w2 <- pos*x[[cols[2]]]
  tr1<-abs(w1-lag_vec(w1));tr2<-abs(w2-lag_vec(w2));tr1[!is.finite(tr1)]<-0;tr2[!is.finite(tr2)]<-0
  cost<-tr1*costs[[cols[3]]]/10000+tr2*costs[[cols[4]]]/10000
  gross<-w1*x[[cols[3]]]+w2*x[[cols[4]]];net<-gross-cost
  data.frame(Date=x$Date,Strategy=spec$Strategy,Signal=sig,Position=pos,Leg1Weight=w1,Leg2Weight=w2,GrossExposure=abs(w1)+abs(w2),GrossReturn=gross,Turnover=tr1+tr2,Cost=cost,NetReturn=net)
}

credit_perf <- function(r){r<-r[is.finite(r)];w<-cumprod(1+r);v<-sd(r)*sqrt(252);dd<-w/cummax(w)-1;data.frame(CAGR=tail(w,1)^(252/length(r))-1,AnnualisedVolatility=v,Sharpe=mean(r)/sd(r)*sqrt(252),MaximumDrawdown=min(dd),Observations=length(r))}

compare_credit_strategies <- function(panel,costs) {
  s<-credit_specs();res<-list();rows<-list()
  for(i in seq_len(nrow(s))){b<-backtest_credit_spec(panel,s[i,],costs);p<-credit_perf(b$NetReturn);p$Strategy<-s$Strategy[i];p$AverageTurnover<-mean(b$Turnover,na.rm=TRUE);p$AverageGrossExposure<-mean(b$GrossExposure,na.rm=TRUE);rows[[i]]<-p;res[[s$Strategy[i]]]<-b}
  tab<-do.call(rbind,rows);rownames(tab)<-NULL;tab<-tab[,c("Strategy","CAGR","AnnualisedVolatility","Sharpe","MaximumDrawdown","AverageTurnover","AverageGrossExposure","Observations")]
  list(performance=tab,results=res,specifications=s)
}
