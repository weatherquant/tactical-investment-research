vol_download <- function(url,dest) {
  dir.create(dirname(dest),recursive=TRUE,showWarnings=FALSE)
  ok <- tryCatch({utils::download.file(url,dest,mode="wb",quiet=TRUE);TRUE},error=function(e)e)
  if(inherits(ok,"error")) stop("Download failed: ",url," | ",conditionMessage(ok))
  if(!file.exists(dest) || file.info(dest)$size==0) stop("Empty download: ",url)
  invisible(dest)
}
vol_read_csv <- function(path_or_url, required=NULL) {
  x <- tryCatch(utils::read.csv(path_or_url,stringsAsFactors=FALSE,check.names=FALSE,na.strings=c("","NA",".")),error=function(e)e)
  if(inherits(x,"error")) stop("CSV parse failed: ",conditionMessage(x))
  if(!nrow(x)) stop("CSV has no rows: ",path_or_url)
  if(!is.null(required)) {miss<-setdiff(required,names(x));if(length(miss))stop("Missing columns: ",paste(miss,collapse=", "))}
  x
}
