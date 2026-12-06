# Paper 5: data-defined crisis and market-regime attribution.
# Crisis windows are derived from SPY drawdowns in the frozen common panel.

crisis_simple <- function(x) exp(x)-1
crisis_compound <- function(x) { z<-crisis_simple(x[is.finite(x)]); if(!length(z)) return(NA_real_); prod(1+z)-1 }

build_spy_drawdown_series <- function(rets) {
  r <- crisis_simple(rets$SPY); r[!is.finite(r)] <- 0
  wealth <- cumprod(1+r); peak <- cummax(wealth); dd <- wealth/peak-1
  data.frame(Date=rets$Date,SPYReturn=r,Wealth=wealth,Drawdown=dd,stringsAsFactors=FALSE)
}

identify_drawdown_episodes <- function(rets,threshold=-0.10,min_days=5L) {
  d <- build_spy_drawdown_series(rets)
  underwater <- d$Drawdown <= threshold
  starts <- which(underwater & !c(FALSE,head(underwater,-1)))
  if(!length(starts)) return(data.frame())
  rows <- lapply(starts,function(s){
    prior_peak <- max(which(seq_along(d$Date)<=s & d$Wealth==cummax(d$Wealth)[s]))
    after <- which(seq_along(d$Date)>s & d$Drawdown>=0)
    recovery <- if(length(after)) after[1] else nrow(d)
    if(recovery-prior_peak+1L < min_days) return(NULL)
    trough <- prior_peak-1L+which.min(d$Drawdown[prior_peak:recovery])
    data.frame(PeakDate=d$Date[prior_peak],StartDate=d$Date[s],TroughDate=d$Date[trough],RecoveryDate=d$Date[recovery],MaxSPYDrawdown=d$Drawdown[trough],CalendarDays=as.integer(d$Date[recovery]-d$Date[prior_peak]),stringsAsFactors=FALSE)
  })
  rows <- Filter(Negate(is.null),rows)
  if(!length(rows)) return(data.frame())
  out <- do.call(rbind,rows)
  out <- out[!duplicated(paste(out$PeakDate,out$RecoveryDate)),]
  rownames(out)<-NULL;out
}

attribute_episode <- function(ep,rets) {
  syms <- setdiff(names(rets),"Date")
  idx <- rets$Date>=ep$PeakDate & rets$Date<=ep$RecoveryDate
  rows <- lapply(syms,function(s){
    z <- crisis_simple(rets[[s]][idx]); z<-z[is.finite(z)]
    w <- if(length(z))cumprod(1+z) else NA_real_
    data.frame(Symbol=s,EpisodeReturn=if(length(z))prod(1+z)-1 else NA_real_,EpisodeWorstDay=if(length(z))min(z) else NA_real_,EpisodeMaxDrawdown=if(length(z))min(w/cummax(w)-1) else NA_real_,stringsAsFactors=FALSE)
  })
  z<-do.call(rbind,rows)
  cbind(ep[rep(1,nrow(z)),],z)
}

build_regime_attribution <- function(rets) {
  spy <- crisis_simple(rets$SPY)
  # Regimes are defined only from contemporaneous SPY return state, not named events.
  state <- cut(spy,breaks=c(-Inf,-0.02,0,0.02,Inf),labels=c("SPY <= -2%","-2% < SPY < 0","0 <= SPY < 2%","SPY >= 2%"),right=FALSE)
  syms <- setdiff(names(rets),"Date")
  rows <- lapply(syms,function(s){
    rr <- crisis_simple(rets[[s]])
    do.call(rbind,lapply(levels(state),function(st){
      ok <- state==st & is.finite(rr)
      data.frame(Symbol=s,Regime=st,Days=sum(ok,na.rm=TRUE),MeanReturn=if(any(ok))mean(rr[ok]) else NA_real_,MedianReturn=if(any(ok))median(rr[ok]) else NA_real_,HitRate=if(any(ok))mean(rr[ok]>0) else NA_real_,stringsAsFactors=FALSE)
    }))
  })
  do.call(rbind,rows)
}

build_crisis_protection_summary <- function(attribution) {
  spy <- attribution[attribution$Symbol=="SPY",c("PeakDate","RecoveryDate","EpisodeReturn","EpisodeMaxDrawdown")]
  names(spy)[3:4] <- c("SPYEpisodeReturn","SPYEpisodeMaxDrawdown")
  z <- merge(attribution,spy,by=c("PeakDate","RecoveryDate"),all.x=TRUE)
  z$ReturnProtectionVsSPY <- z$EpisodeReturn-z$SPYEpisodeReturn
  z$DrawdownProtectionVsSPY <- abs(z$SPYEpisodeMaxDrawdown)-abs(z$EpisodeMaxDrawdown)
  z
}

run_option_crisis_attribution <- function(option_panel,threshold=-0.10,output_dir="05_option_overlays/output/tables") {
  rets <- option_panel$primary_returns
  episodes <- identify_drawdown_episodes(rets,threshold=threshold)
  if(!nrow(episodes)) stop("No SPY drawdown episodes found")
  att <- do.call(rbind,lapply(seq_len(nrow(episodes)),function(i)attribute_episode(episodes[i,],rets)))
  protection <- build_crisis_protection_summary(att)
  regimes <- build_regime_attribution(rets)
  dir.create(output_dir,recursive=TRUE,showWarnings=FALSE)
  utils::write.csv(episodes,file.path(output_dir,"spy_drawdown_episodes.csv"),row.names=FALSE)
  utils::write.csv(protection,file.path(output_dir,"crisis_attribution.csv"),row.names=FALSE)
  utils::write.csv(regimes,file.path(output_dir,"daily_market_regime_attribution.csv"),row.names=FALSE)
  list(episodes=episodes,attribution=protection,regimes=regimes)
}
