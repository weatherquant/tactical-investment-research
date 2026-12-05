fetch_cboe_index <- function(name,url,config=volatility_config) {
  dest <- file.path(config$paths$raw,paste0(name,"_History.csv"))
  vol_download(url,dest)
  x <- vol_read_csv(dest,c("DATE"))
  names(x) <- toupper(names(x)); x$Date <- as.Date(x$DATE,format="%m/%d/%Y")
  value_col <- if("CLOSE" %in% names(x)) "CLOSE" else name
  if(!value_col %in% names(x)) stop("No usable value column for ",name)
  out <- data.frame(Date=x$Date,Index=name,Value=suppressWarnings(as.numeric(x[[value_col]])),Source="Cboe",stringsAsFactors=FALSE)
  out <- out[is.finite(out$Value)&!is.na(out$Date),];out[order(out$Date),]
}
fetch_all_cboe_indices <- function(config=volatility_config) {
  out <- do.call(rbind,lapply(names(config$cboe_index_urls),function(n){message("Downloading Cboe index: ",n);fetch_cboe_index(n,config$cboe_index_urls[[n]],config)}))
  saveRDS(out,file.path(config$paths$processed,"cboe_indices.rds"));out
}
