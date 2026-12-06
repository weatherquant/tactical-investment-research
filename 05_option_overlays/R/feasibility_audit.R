write_option_data_feasibility <- function(cboe_result,equity,config=option_overlay_config) {
  cboe <- cboe_result$audit
  benchmark_row <- data.frame(Symbol=config$equity_symbol,Description="Investable equity total-return proxy",Status=if(nrow(equity))"available" else "unavailable",FirstDate=if(nrow(equity))as.character(min(equity$Date)) else NA_character_,LastDate=if(nrow(equity))as.character(max(equity$Date)) else NA_character_,Observations=nrow(equity),URL=NA_character_)
  coverage <- rbind(cboe,benchmark_row)
  utils::write.csv(coverage,file.path(config$paths$tables,"data_coverage.csv"),row.names=FALSE)

  source_matrix <- data.frame(
    Dataset=c("Published strategy index levels","Detailed option constituents and roll inputs","Historical option quotes/trades/IV/Greeks","Underlying equity proxy"),
    IntendedUse=c("Observed benchmark returns","Exact benchmark replication and roll attribution","Independent option-level replication/model validation","Investable unhedged comparator"),
    Source=c("Cboe public historical index CSVs","Cboe DataShop","Cboe DataShop or another licensed vendor","Yahoo Finance via yfhist"),
    PublicDownload=c("Yes, subject to endpoint availability","No; commercial product","No; detailed history is commercial","Yes"),
    RepositoryTreatment=c("Download script; do not assume redistribution rights","Do not redistribute","Do not redistribute","Download script; check upstream terms"),
    stringsAsFactors=FALSE
  )
  utils::write.csv(source_matrix,file.path(config$paths$tables,"source_feasibility_matrix.csv"),row.names=FALSE)
  coverage
}
