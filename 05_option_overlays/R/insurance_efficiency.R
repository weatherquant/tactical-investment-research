# Paper 5: cost and efficiency of portfolio insurance.
# Uses frozen common-sample and crisis-attribution outputs only.

safe_ratio <- function(num, den) ifelse(is.finite(den) & den > 0, num / den, NA_real_)

build_full_sample_insurance_efficiency <- function(option_panel) {
  p <- option_panel$performance
  p <- p[p$Sample == "Primary common sample", ]
  cpt <- option_panel$capture
  cpt <- cpt[cpt$Sample == "Primary common sample", ]
  spy <- p[p$Symbol == "SPY", ]
  x <- p[p$Symbol != "SPY", ]

  x$CAGRSacrifice <- spy$CAGR - x$CAGR
  x$VolatilityReduction <- spy$AnnualisedVolatility - x$AnnualisedVolatility
  x$DrawdownReduction <- abs(spy$MaximumDrawdown) - abs(x$MaximumDrawdown)
  x$ES95Reduction <- abs(spy$ExpectedShortfall95) - abs(x$ExpectedShortfall95)
  x$WorstMonthReduction <- abs(spy$WorstMonth) - abs(x$WorstMonth)
  x$ProtectionEfficiency_ES <- safe_ratio(x$ES95Reduction, x$CAGRSacrifice)
  x$ProtectionEfficiency_DD <- safe_ratio(x$DrawdownReduction, x$CAGRSacrifice)
  x$ProtectionEfficiency_WorstMonth <- safe_ratio(x$WorstMonthReduction, x$CAGRSacrifice)

  x <- merge(x,cpt[,c("Symbol","UpsideCapture","DownsideCapture","DownDayProtectionRate")],by="Symbol",all.x=TRUE)
  x$UpsideForgone <- 1 - x$UpsideCapture
  x$DownsideAvoided <- 1 - x$DownsideCapture
  x$CaptureEfficiency <- safe_ratio(x$DownsideAvoided,x$UpsideForgone)

  x[,c("Symbol","CAGR","AnnualisedVolatility","MaximumDrawdown","ExpectedShortfall95","CAGRSacrifice","VolatilityReduction","DrawdownReduction","ES95Reduction","WorstMonthReduction","ProtectionEfficiency_ES","ProtectionEfficiency_DD","ProtectionEfficiency_WorstMonth","UpsideCapture","DownsideCapture","UpsideForgone","DownsideAvoided","CaptureEfficiency","DownDayProtectionRate")]
}

build_episode_insurance_efficiency <- function(option_crisis) {
  a <- option_crisis$attribution
  spy <- a[a$Symbol=="SPY",c("PeakDate","RecoveryDate","EpisodeReturn","EpisodeMaxDrawdown")]
  names(spy)[3:4] <- c("SPYReturn","SPYMaxDrawdown")
  x <- a[a$Symbol!="SPY",]
  # attribution already contains SPY fields; use explicit merge only if unavailable.
  if(!all(c("SPYEpisodeReturn","SPYEpisodeMaxDrawdown") %in% names(x))) {
    x <- merge(x,spy,by=c("PeakDate","RecoveryDate"),all.x=TRUE)
    x$SPYEpisodeReturn <- x$SPYReturn
    x$SPYEpisodeMaxDrawdown <- x$SPYMaxDrawdown
  }
  x$RecoveryLagCost <- x$SPYEpisodeReturn - x$EpisodeReturn
  x$EpisodeDrawdownReduction <- abs(x$SPYEpisodeMaxDrawdown)-abs(x$EpisodeMaxDrawdown)
  x$EpisodeEfficiency <- ifelse(x$RecoveryLagCost>0,x$EpisodeDrawdownReduction/x$RecoveryLagCost,NA_real_)
  x[,c("PeakDate","TroughDate","RecoveryDate","Symbol","EpisodeReturn","SPYEpisodeReturn","EpisodeMaxDrawdown","SPYEpisodeMaxDrawdown","RecoveryLagCost","EpisodeDrawdownReduction","EpisodeEfficiency")]
}

summarise_episode_tradeoff <- function(episode_efficiency) {
  syms <- unique(episode_efficiency$Symbol)
  do.call(rbind,lapply(syms,function(s){
    z <- episode_efficiency[episode_efficiency$Symbol==s,]
    data.frame(Symbol=s,Episodes=nrow(z),EpisodesWithDrawdownProtection=sum(z$EpisodeDrawdownReduction>0,na.rm=TRUE),EpisodesWithPositiveReturnProtection=sum(z$EpisodeReturn>z$SPYEpisodeReturn,na.rm=TRUE),MedianDrawdownReduction=median(z$EpisodeDrawdownReduction,na.rm=TRUE),MeanDrawdownReduction=mean(z$EpisodeDrawdownReduction,na.rm=TRUE),MedianRecoveryLagCost=median(z$RecoveryLagCost,na.rm=TRUE),MeanRecoveryLagCost=mean(z$RecoveryLagCost,na.rm=TRUE),MedianEpisodeEfficiency=if(any(is.finite(z$EpisodeEfficiency)))median(z$EpisodeEfficiency,na.rm=TRUE) else NA_real_,stringsAsFactors=FALSE)
  }))
}

run_insurance_efficiency <- function(option_panel,option_crisis,output_dir="05_option_overlays/output/tables") {
  full <- build_full_sample_insurance_efficiency(option_panel)
  episode <- build_episode_insurance_efficiency(option_crisis)
  episode_summary <- summarise_episode_tradeoff(episode)
  dir.create(output_dir,recursive=TRUE,showWarnings=FALSE)
  utils::write.csv(full,file.path(output_dir,"full_sample_insurance_efficiency.csv"),row.names=FALSE)
  utils::write.csv(episode,file.path(output_dir,"episode_insurance_efficiency.csv"),row.names=FALSE)
  utils::write.csv(episode_summary,file.path(output_dir,"episode_tradeoff_summary.csv"),row.names=FALSE)
  list(full_sample=full,episodes=episode,episode_summary=episode_summary)
}
