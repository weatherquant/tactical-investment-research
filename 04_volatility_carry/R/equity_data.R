fetch_equity_proxy <- function(config=volatility_config) {
  if(!requireNamespace("yfhist",quietly=TRUE)) stop("Install yfhist: install.packages('yfhist')")
  x <- yfhist::get_data(config$equity_symbol,from_date=format(config$start_date,"%Y-%m-%d"),to_date=format(config$end_date,"%Y-%m-%d"),interval="1d")
  if(is.list(x)&&!is.data.frame(x)) x<-x[[1]]
  x<-as.data.frame(x);names(x)<-tolower(names(x));dc<-intersect(c("date","index","datetime"),names(x))[1]
  if(is.na(dc)) stop("No recognised date column returned for ",config$equity_symbol)
  ac<-intersect(c("adjclose","adjusted","adjusted_close"),names(x))[1];if(is.na(ac))ac<-"close"
  out<-data.frame(Date=as.Date(x[[dc]]),Symbol=config$equity_symbol,Adjusted=as.numeric(x[[ac]]),Close=as.numeric(x$close),Source="Yahoo Finance via yfhist")
  out<-out[is.finite(out$Adjusted)&!is.na(out$Date),];out<-out[order(out$Date),]
  saveRDS(out,file.path(config$paths$processed,"equity_proxy.rds"));out
}
