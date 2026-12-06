# Paper 5 robustness and publication figures.
# Requires option_panel, option_crisis, and option_efficiency in memory.

option_names <- c(
  SPY="SPY",
  BXM="ATM buy-write",
  PUT="Cash-secured put-write",
  PPUT="5% OTM protective put",
  CLL="95-110 collar",
  CLLZ="Zero-cost put-spread collar",
  BXY="2% OTM buy-write",
  BXMD="30-delta buy-write"
)

robust_stats <- function(rets, sample_label) {
  rows <- lapply(setdiff(names(rets),"Date"),function(s){
    z <- panel_stats(rets[[s]],rets$Date)
    z$Sample <- sample_label; z$Symbol <- s; z
  })
  x <- do.call(rbind,rows); rownames(x)<-NULL
  x[,c("Sample","Symbol",setdiff(names(x),c("Sample","Symbol")))]
}

build_subperiod_robustness <- function(rets) {
  periods <- list(
    `2008-2012`=c(as.Date("2008-08-26"),as.Date("2012-12-31")),
    `2013-2017`=c(as.Date("2013-01-01"),as.Date("2017-12-31")),
    `2018-2022`=c(as.Date("2018-01-01"),as.Date("2022-12-31")),
    `2023-2026`=c(as.Date("2023-01-01"),max(rets$Date))
  )
  do.call(rbind,lapply(names(periods),function(n){
    p<-periods[[n]]; z<-rets[rets$Date>=p[1]&rets$Date<=p[2],]
    robust_stats(z,n)
  }))
}

build_exclusion_sensitivity <- function(option_feasibility, exclusions=as.Date(c("2009-10-16","2013-03-11","2013-03-12"))) {
  idx<-option_feasibility$cboe; eq<-option_feasibility$equity
  syms<-c("BXM","PUT","PPUT","CLL","CLLZ","BXY","BXMD")
  pieces<-lapply(syms,function(s){z<-idx[idx$Symbol==s,c("Date","Level")];names(z)[2]<-s;z})
  e<-eq[,c("Date","Level")];names(e)[2]<-"SPY"
  levels<-Reduce(function(a,b)merge(a,b,by="Date",all=FALSE),c(list(e),pieces))
  levels<-levels[levels$Date>=as.Date("2008-08-26"),]
  rets<-data.frame(Date=levels$Date)
  for(s in setdiff(names(levels),"Date")) rets[[s]]<-panel_daily_return(levels[[s]])
  raw<-robust_stats(rets,"Raw published histories")
  clean<-robust_stats(rets[!rets$Date%in%exclusions,],"Documented exclusions")
  rbind(raw,clean)
}

save_plot <- function(p,path,w=9,h=5.5) ggplot2::ggsave(path,p,width=w,height=h,dpi=220)
option_theme <- function() ggplot2::theme_minimal(base_size=11)+ggplot2::theme(plot.title=ggplot2::element_text(face="bold"),panel.grid.minor=ggplot2::element_blank(),legend.position="bottom")

build_option_figures <- function(option_panel,option_crisis,option_efficiency,output_dir="05_option_overlays/output/figures") {
  if(!requireNamespace("ggplot2",quietly=TRUE)||!requireNamespace("scales",quietly=TRUE)) stop("Install ggplot2 and scales")
  main<-file.path(output_dir,"main");app<-file.path(output_dir,"appendix")
  dir.create(main,recursive=TRUE,showWarnings=FALSE);dir.create(app,recursive=TRUE,showWarnings=FALSE)

  # Wealth paths.
  r<-option_panel$primary_returns
  long<-do.call(rbind,lapply(setdiff(names(r),"Date"),function(s){x<-crisis_simple(r[[s]]);x[!is.finite(x)]<-0;data.frame(Date=r$Date,Wealth=cumprod(1+x),Symbol=s)}))
  long$Strategy<-unname(option_names[long$Symbol])
  p<-ggplot2::ggplot(long,ggplot2::aes(Date,Wealth,colour=Strategy))+ggplot2::geom_line(linewidth=.65)+ggplot2::scale_y_log10()+ggplot2::labs(title="Observed option-overlay benchmark wealth",subtitle="Common sample; logarithmic scale",x=NULL,y="Growth of $1 (log scale)",colour=NULL)+option_theme()
  save_plot(p,file.path(main,"01_wealth_paths.png"),10,6)

  # Drawdowns.
  dd<-do.call(rbind,lapply(setdiff(names(r),"Date"),function(s){x<-crisis_simple(r[[s]]);x[!is.finite(x)]<-0;w<-cumprod(1+x);data.frame(Date=r$Date,Drawdown=w/cummax(w)-1,Symbol=s)}))
  dd$Strategy<-unname(option_names[dd$Symbol])
  keep<-dd$Symbol%in%c("SPY","PPUT","CLL","BXM","PUT")
  p<-ggplot2::ggplot(dd[keep,],ggplot2::aes(Date,Drawdown,colour=Strategy))+ggplot2::geom_line()+ggplot2::scale_y_continuous(labels=scales::label_percent())+ggplot2::labs(title="Drawdowns of equity and principal overlay benchmarks",x=NULL,y=NULL,colour=NULL)+option_theme()
  save_plot(p,file.path(main,"02_drawdowns.png"),10,6)

  # Growth-protection frontier.
  f<-option_efficiency$full_sample
  p<-ggplot2::ggplot(f,ggplot2::aes(CAGRSacrifice,DrawdownReduction,label=Symbol,colour=ES95Reduction))+ggplot2::geom_point(size=3)+ggplot2::geom_text(nudge_y=.008)+ggplot2::scale_x_continuous(labels=scales::label_percent())+ggplot2::scale_y_continuous(labels=scales::label_percent())+ggplot2::labs(title="Growth surrendered versus drawdown protection",x="CAGR sacrificed relative to SPY",y="Maximum-drawdown reduction",colour="ES reduction")+option_theme()
  save_plot(p,file.path(main,"03_growth_protection_frontier.png"),9,6)

  # Full-sample efficiency.
  p<-ggplot2::ggplot(f,ggplot2::aes(reorder(Symbol,ProtectionEfficiency_DD),ProtectionEfficiency_DD,fill=Symbol%in%c("PPUT","CLL")))+ggplot2::geom_col(show.legend=FALSE)+ggplot2::coord_flip()+ggplot2::scale_fill_manual(values=c("TRUE"="#1F4E79","FALSE"="#A6A6A6"))+ggplot2::labs(title="Drawdown reduction per unit of CAGR sacrificed",x=NULL,y="Drawdown-efficiency ratio")+option_theme()
  save_plot(p,file.path(main,"04_drawdown_efficiency.png"),8,5.5)

  # Crisis episode heatmap.
  e<-option_efficiency$episodes
  e$Episode<-paste(format(e$PeakDate,"%Y-%m"),format(e$RecoveryDate,"%Y-%m"),sep=" to ")
  p<-ggplot2::ggplot(e,ggplot2::aes(Episode,Symbol,fill=EpisodeDrawdownReduction))+ggplot2::geom_tile()+ggplot2::scale_fill_gradient2(low="#B22222",mid="white",high="#166534",midpoint=0,labels=scales::label_percent())+ggplot2::labs(title="Drawdown protection across data-defined episodes",x=NULL,y=NULL,fill="Reduction vs SPY")+option_theme()+ggplot2::theme(axis.text.x=ggplot2::element_text(angle=45,hjust=1))
  save_plot(p,file.path(main,"05_episode_heatmap.png"),11,5.5)

  # Severe-down-day performance.
  rg<-option_crisis$regimes;rg<-rg[rg$Regime=="SPY <= -2%",]
  p<-ggplot2::ggplot(rg,ggplot2::aes(reorder(Symbol,MeanReturn),MeanReturn,fill=Symbol%in%c("PPUT","CLL")))+ggplot2::geom_col(show.legend=FALSE)+ggplot2::coord_flip()+ggplot2::scale_y_continuous(labels=scales::label_percent())+ggplot2::scale_fill_manual(values=c("TRUE"="#1F4E79","FALSE"="#A6A6A6"))+ggplot2::labs(title="Average return when SPY loses at least 2%",x=NULL,y="Mean daily return")+option_theme()
  save_plot(p,file.path(main,"06_severe_down_days.png"),8,5.5)

  invisible(list(wealth=long,drawdowns=dd))
}

run_option_robustness_figures <- function(option_panel,option_crisis,option_efficiency,option_feasibility,table_dir="05_option_overlays/output/tables") {
  extended <- robust_stats(option_panel$extended_returns,"Extended sample without CLL")
  primary <- robust_stats(option_panel$primary_returns,"Primary common sample")
  subperiod <- build_subperiod_robustness(option_panel$primary_returns)
  exclusion <- build_exclusion_sensitivity(option_feasibility)
  dir.create(table_dir,recursive=TRUE,showWarnings=FALSE)
  utils::write.csv(rbind(primary,extended),file.path(table_dir,"sample_robustness.csv"),row.names=FALSE)
  utils::write.csv(subperiod,file.path(table_dir,"subperiod_robustness.csv"),row.names=FALSE)
  utils::write.csv(exclusion,file.path(table_dir,"exclusion_sensitivity.csv"),row.names=FALSE)
  build_option_figures(option_panel,option_crisis,option_efficiency)
  list(samples=rbind(primary,extended),subperiods=subperiod,exclusion_sensitivity=exclusion)
}
