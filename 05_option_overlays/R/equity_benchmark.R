fetch_equity_benchmark <- function(config=option_overlay_config) {
  if(!requireNamespace("yfhist",quietly=TRUE)) stop("Install yfhist: install.packages('yfhist')")
  x <- yfhist::get_data(config$equity_symbol,from_date=format(config$start_date,"%Y-%m-%d"),to_date=format(config$end_date,"%Y-%m-%d"),interval="1d")
  if(is.list(x)&&!is.data.frame(x))x<-x[[1]]
  x<-as.data.frame(x);names(x)<-tolower(names(x));dc<-intersect(c("date","index","datetime"),names(x))[1]
  ac<-intersect(c("adjclose","adjusted","adjusted_close"),names(x))[1];if(is.na(ac))ac<-"close"
  if(is.na(dc)||!ac%in%names(x))stop("Unrecognised yfhist result")
  out<-data.frame(Date=as.Date(x[[dc]]),Symbol=config$equity_symbol,Level=as.numeric(x[[ac]]),Source="Yahoo Finance via yfhist",stringsAsFactors=FALSE)
  out<-out[!is.na(out$Date)&is.finite(out$Level)&out$Level>0,];out<-out[order(out$Date),]
  saveRDS(out,file.path(config$paths$processed,"equity_benchmark.rds"));out
}
