fetch_cboe_overlay_index <- function(symbol,config=option_overlay_config,refresh=FALSE) {
  url <- config$cboe_url(symbol)
  path <- file.path(config$paths$cboe_raw,paste0(symbol,"_History.csv"))
  if(refresh || !file.exists(path)) {
    message("Cboe benchmark: ",symbol)
    ok <- overlay_download(url,path)
    if(!ok) return(list(data=NULL,status="download_failed",url=url,path=path))
  }
  dat <- overlay_parse_cboe(path,symbol)
  if(is.null(dat)||!nrow(dat)) return(list(data=NULL,status="parse_failed",url=url,path=path))
  list(data=dat,status="available",url=url,path=path)
}

fetch_all_cboe_overlay_indices <- function(config=option_overlay_config,refresh=FALSE) {
  ans <- lapply(names(config$cboe_indices),fetch_cboe_overlay_index,config=config,refresh=refresh)
  names(ans) <- names(config$cboe_indices)
  rows <- Filter(Negate(is.null),lapply(ans,`[[`,"data"))
  data <- if(length(rows))do.call(rbind,rows) else data.frame()
  audit <- do.call(rbind,lapply(names(ans),function(s){
    z<-ans[[s]];d<-z$data
    data.frame(Symbol=s,Description=unname(config$cboe_indices[s]),Status=z$status,
      FirstDate=if(!is.null(d)&&nrow(d))as.character(min(d$Date)) else NA_character_,
      LastDate=if(!is.null(d)&&nrow(d))as.character(max(d$Date)) else NA_character_,
      Observations=if(!is.null(d))nrow(d) else 0L,URL=z$url,stringsAsFactors=FALSE)
  }))
  if(nrow(data))saveRDS(data,file.path(config$paths$processed,"cboe_option_benchmarks.rds"))
  utils::write.csv(audit,file.path(config$paths$tables,"cboe_data_availability.csv"),row.names=FALSE)
  list(data=data,audit=audit)
}
