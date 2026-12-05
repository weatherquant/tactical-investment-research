# Paper 4 crisis attribution for the frozen primary strategy.
# Data-derived episodes only: no hand-selected event dates.

vx_compound <- function(r) prod(1+r[is.finite(r)])-1

identify_vx_stress_episodes <- function(panel,max_gap_days=5L,min_episode_days=2L) {
  d <- panel$Date[panel$StressState %in% TRUE]
  if(!length(d)) return(data.frame())
  grp <- cumsum(c(TRUE,as.integer(diff(d))>max_gap_days))
  ep <- lapply(split(d,grp),function(z)data.frame(Start=min(z),End=max(z),StressDays=length(z)))
  out <- do.call(rbind,ep);rownames(out)<-NULL
  out[out$StressDays>=min_episode_days,]
}

attribute_vx_episode <- function(start,end,decomposition,engine) {
  p <- decomposition$panel
  primary <- decomposition$results$CarryPlusCrashControl
  longsw <- decomposition$results$CrashControlLongSwitch
  idx <- p$Date>=start & p$Date<=end
  pe <- primary$Date>=start & primary$Date<=end
  le <- longsw$Date>=start & longsw$Date<=end
  data.frame(
    Start=start,End=end,
    StressDays=sum(p$StressState[idx],na.rm=TRUE),
    PeakVIX=max(p$VIX[idx],na.rm=TRUE),
    MinCurveSlope=min(p$CurveSlope[idx],na.rm=TRUE),
    MaxVVIX=max(p$VVIX[idx],na.rm=TRUE),
    PrimaryReturn=vx_compound(primary$NetReturn[pe]),
    PrimaryMeanExposure=mean(primary$AppliedExposure[pe],na.rm=TRUE),
    PrimaryWorstDay=min(primary$NetReturn[pe],na.rm=TRUE),
    LongSwitchReturn=vx_compound(longsw$NetReturn[le]),
    LongSwitchMeanExposure=mean(longsw$AppliedExposure[le],na.rm=TRUE),
    LongSwitchWorstDay=min(longsw$NetReturn[le],na.rm=TRUE),
    stringsAsFactors=FALSE
  )
}

build_vx_crisis_attribution <- function(vx_decomposition,vx_engine,output_dir="04_volatility_carry/output/tables") {
  episodes <- identify_vx_stress_episodes(vx_decomposition$panel)
  rows <- lapply(seq_len(nrow(episodes)),function(i) attribute_vx_episode(episodes$Start[i],episodes$End[i],vx_decomposition,vx_engine))
  attribution <- if(length(rows))do.call(rbind,rows) else data.frame()
  if(nrow(attribution)) attribution <- attribution[order(attribution$PeakVIX,decreasing=TRUE),]
  dir.create(output_dir,recursive=TRUE,showWarnings=FALSE)
  utils::write.csv(episodes,file.path(output_dir,"vx_stress_episodes.csv"),row.names=FALSE)
  utils::write.csv(attribution,file.path(output_dir,"vx_crisis_attribution.csv"),row.names=FALSE)
  list(episodes=episodes,attribution=attribution)
}
