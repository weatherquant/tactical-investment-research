overlay_download <- function(url,dest) {
  dir.create(dirname(dest),recursive=TRUE,showWarnings=FALSE)
  tmp <- tempfile(fileext=".csv")
  ok <- tryCatch({utils::download.file(url,tmp,mode="wb",quiet=TRUE);TRUE},error=function(e)FALSE)
  if(!ok || !file.exists(tmp) || file.info(tmp)$size==0) {
    if(file.exists(tmp)) unlink(tmp)
    return(FALSE)
  }
  file.copy(tmp,dest,overwrite=TRUE);unlink(tmp);TRUE
}

overlay_parse_cboe <- function(path,symbol) {
  x <- tryCatch(utils::read.csv(path,stringsAsFactors=FALSE,check.names=FALSE),error=function(e)NULL)
  if(is.null(x)||!nrow(x)||!"DATE"%in%names(x)) return(NULL)
  value_candidates <- setdiff(names(x),"DATE")
  if(!length(value_candidates)) return(NULL)
  value_col <- if(symbol%in%names(x)) symbol else value_candidates[1]
  out <- data.frame(Date=as.Date(x$DATE,format="%m/%d/%Y"),Symbol=symbol,Level=suppressWarnings(as.numeric(x[[value_col]])),Source="Cboe public historical index CSV",stringsAsFactors=FALSE)
  out <- out[!is.na(out$Date)&is.finite(out$Level)&out$Level>0,]
  out[order(out$Date),]
}
