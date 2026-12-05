# Paper 4 final robustness layer for the two retained strategies.
# No new signals are introduced here.
retained_vx_strategies <- c("CarryPlusCrashControl","CrashControlLongSwitch")

vx_perf_from_path <- function(x) {
  p <- vx_tail_stats(x$NetReturn,x$Date)
  p$AverageAbsExposure <- mean(abs(x$AppliedExposure),na.rm=TRUE)
  p$AverageTurnover <- mean(x$Turnover,na.rm=TRUE)
  p$AnnualisedCost <- mean(x$Cost,na.rm=TRUE)*252
  p$ActiveDays <- sum(abs(x$AppliedExposure)>0,na.rm=TRUE)
  p
}

run_vx_parameter_robustness <- function(vx_engine) {
  specs <- expand.grid(
    Strategy=retained_vx_strategies,
    TargetVol=c(0.05,0.10,0.15),
    CostBps=c(2,4),
    RollDTE=c(3L,5L,7L),
    stringsAsFactors=FALSE
  )
  rows <- vector("list",nrow(specs))
  for(i in seq_len(nrow(specs))) {
    eng <- run_vx_futures_engine(volatility_data,roll_dte=specs$RollDTE[i])
    dec <- compare_frozen_vx_strategies(eng,target_vol=specs$TargetVol[i],max_abs_exposure=1,one_way_cost_bps=specs$CostBps[i])
    p <- dec$performance[dec$performance$Strategy==specs$Strategy[i],]
    rows[[i]] <- data.frame(specs[i,],p[,setdiff(names(p),"Strategy")],check.names=FALSE)
  }
  do.call(rbind,rows)
}

vx_calendar_year <- function(path) {
  path$Year <- format(path$Date,"%Y")
  rows <- lapply(split(path,path$Year),function(x){p<-vx_perf_from_path(x);data.frame(Year=x$Year[1],p)})
  do.call(rbind,rows)
}

vx_leave_one_year_out <- function(path) {
  year <- format(path$Date,"%Y");ys<-sort(unique(year))
  rows<-lapply(ys,function(y){x<-path[year!=y,];p<-vx_perf_from_path(x);data.frame(ExcludedYear=y,p)})
  do.call(rbind,rows)
}

vx_stress_attribution <- function(decomposition,strategy) {
  p <- decomposition$panel
  b <- decomposition$results[[strategy]]
  state <- ifelse(p$StressState,"Stress","Normal")
  rows <- lapply(c("Normal","Stress"),function(s){idx<-state==s;p1<-vx_tail_stats(b$NetReturn[idx],b$Date[idx]);data.frame(State=s,Days=sum(idx),ActiveDays=sum(abs(b$AppliedExposure[idx])>0,na.rm=TRUE),MeanExposure=mean(b$AppliedExposure[idx],na.rm=TRUE),p1)})
  do.call(rbind,rows)
}

run_vx_final_robustness <- function(vx_engine,vx_decomposition,output_dir="04_volatility_carry/output/tables") {
  dir.create(output_dir,recursive=TRUE,showWarnings=FALSE)
  parameter_grid <- run_vx_parameter_robustness(vx_engine)
  yearly <- do.call(rbind,lapply(retained_vx_strategies,function(s){x<-vx_calendar_year(vx_decomposition$results[[s]]);x$Strategy<-s;x}))
  loYo <- do.call(rbind,lapply(retained_vx_strategies,function(s){x<-vx_leave_one_year_out(vx_decomposition$results[[s]]);x$Strategy<-s;x}))
  stress <- do.call(rbind,lapply(retained_vx_strategies,function(s){x<-vx_stress_attribution(vx_decomposition,s);x$Strategy<-s;x}))
  utils::write.csv(parameter_grid,file.path(output_dir,"vx_parameter_robustness.csv"),row.names=FALSE)
  utils::write.csv(yearly,file.path(output_dir,"vx_calendar_year.csv"),row.names=FALSE)
  utils::write.csv(loYo,file.path(output_dir,"vx_leave_one_year_out.csv"),row.names=FALSE)
  utils::write.csv(stress,file.path(output_dir,"vx_stress_attribution.csv"),row.names=FALSE)
  list(parameter_grid=parameter_grid,calendar_year=yearly,leave_one_year_out=loYo,stress_attribution=stress)
}
