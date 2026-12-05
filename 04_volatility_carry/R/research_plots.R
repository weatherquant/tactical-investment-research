# Paper 4 publication figures. Requires vx_decomposition, vx_robustness, vx_crisis.
req<-c("ggplot2","scales");missing<-req[!vapply(req,requireNamespace,logical(1),quietly=TRUE)];if(length(missing))stop("Missing packages: ",paste(missing,collapse=", "))
out_main<-"04_volatility_carry/output/figures/main";out_app<-"04_volatility_carry/output/figures/appendix";dir.create(out_main,recursive=TRUE,showWarnings=FALSE);dir.create(out_app,recursive=TRUE,showWarnings=FALSE)
th<-function()ggplot2::theme_minimal(base_size=11)+ggplot2::theme(plot.title=ggplot2::element_text(face="bold"),panel.grid.minor=ggplot2::element_blank(),legend.position="bottom")
savep<-function(p,file,w=9,h=5.5)ggplot2::ggsave(file,p,width=w,height=h,dpi=220)

# Strategy comparison
z<-vx_decomposition$performance
p<-ggplot2::ggplot(z,ggplot2::aes(reorder(Strategy,Sharpe),Sharpe,fill=Strategy=="CarryPlusCrashControl"))+ggplot2::geom_col(show.legend=FALSE)+ggplot2::coord_flip()+ggplot2::scale_fill_manual(values=c("TRUE"="#1F4E79","FALSE"="#A6A6A6"))+ggplot2::labs(title="Frozen volatility strategy decomposition",subtitle="Net Sharpe ratio, contract-aware VX implementation",x=NULL,y="Sharpe ratio")+th();savep(p,file.path(out_main,"01_strategy_decomposition.png"),10,6)

# Wealth paths: always short vs primary
getnav<-function(x,label){r<-ifelse(is.finite(x$NetReturn),x$NetReturn,0);data.frame(Date=x$Date,NAV=cumprod(1+r),Strategy=label)}
n<-rbind(getnav(vx_decomposition$results$AlwaysShort,"Always short VX"),getnav(vx_decomposition$results$CarryPlusCrashControl,"Carry + crash control"))
p<-ggplot2::ggplot(n,ggplot2::aes(Date,NAV,colour=Strategy))+ggplot2::geom_line(linewidth=.7)+ggplot2::labs(title="Naive short volatility versus crash-controlled carry",x=NULL,y="Growth of $1",colour=NULL)+th();savep(p,file.path(out_main,"02_nav_comparison.png"))

# Drawdown comparison
mkdd<-function(x,label){r<-ifelse(is.finite(x$NetReturn),x$NetReturn,0);w<-cumprod(1+r);data.frame(Date=x$Date,Drawdown=w/cummax(w)-1,Strategy=label)}
d<-rbind(mkdd(vx_decomposition$results$AlwaysShort,"Always short VX"),mkdd(vx_decomposition$results$CarryPlusCrashControl,"Carry + crash control"))
p<-ggplot2::ggplot(d,ggplot2::aes(Date,Drawdown,colour=Strategy))+ggplot2::geom_line()+ggplot2::scale_y_continuous(labels=scales::label_percent())+ggplot2::labs(title="Drawdown comparison",x=NULL,y=NULL,colour=NULL)+th();savep(p,file.path(out_main,"03_drawdown_comparison.png"))

# Risk-return plane
p<-ggplot2::ggplot(z,ggplot2::aes(AnnualisedVolatility,CAGR,label=Strategy,colour=MaximumDrawdown))+ggplot2::geom_point(size=3)+ggplot2::geom_text(check_overlap=TRUE,nudge_y=.002,size=3)+ggplot2::scale_x_continuous(labels=scales::label_percent())+ggplot2::scale_y_continuous(labels=scales::label_percent())+ggplot2::labs(title="Return, volatility and drawdown across frozen strategies",x="Annualised volatility",y="CAGR",colour="Max drawdown")+th();savep(p,file.path(out_main,"04_risk_return.png"),10,6)

# Calendar-year primary
cy<-vx_robustness$calendar_year;cy<-cy[cy$Strategy=="CarryPlusCrashControl",]
p<-ggplot2::ggplot(cy,ggplot2::aes(Year,CAGR,fill=CAGR>0))+ggplot2::geom_col(show.legend=FALSE)+ggplot2::scale_y_continuous(labels=scales::label_percent())+ggplot2::scale_fill_manual(values=c("TRUE"="#166534","FALSE"="#B22222"))+ggplot2::labs(title="Crash-controlled carry by calendar year",x=NULL,y="CAGR")+th();savep(p,file.path(out_main,"05_calendar_year.png"),10,5)

# Leave one year out
lo<-vx_robustness$leave_one_year_out;lo<-lo[lo$Strategy=="CarryPlusCrashControl",]
p<-ggplot2::ggplot(lo,ggplot2::aes(ExcludedYear,Sharpe))+ggplot2::geom_col(fill="#6A3D9A")+ggplot2::labs(title="Leave-one-year-out robustness",x="Excluded year",y="Sharpe ratio")+th();savep(p,file.path(out_main,"06_leave_one_year_out.png"),10,5)

# Parameter robustness heatmap at 10% target, primary
pg<-vx_robustness$parameter_grid;pg<-pg[pg$Strategy=="CarryPlusCrashControl" & pg$TargetVol==.10,]
p<-ggplot2::ggplot(pg,ggplot2::aes(factor(RollDTE),factor(CostBps),fill=Sharpe))+ggplot2::geom_tile()+ggplot2::geom_text(ggplot2::aes(label=sprintf("%.2f",Sharpe)))+ggplot2::labs(title="Implementation robustness of the primary strategy",subtitle="10% volatility target",x="Roll DTE",y="One-way cost (bps)",fill="Sharpe")+th();savep(p,file.path(out_main,"07_parameter_robustness.png"),7,4.5)

# Stress episodes
if(nrow(vx_crisis$attribution)){
  ca<-head(vx_crisis$attribution,10);ca$Episode<-paste(ca$Start,ca$End,sep=" to ")
  p<-ggplot2::ggplot(ca,ggplot2::aes(reorder(Episode,PeakVIX),PeakVIX))+ggplot2::geom_col(fill="#8B1A1A")+ggplot2::coord_flip()+ggplot2::labs(title="Largest data-defined volatility stress episodes",x=NULL,y="Peak VIX")+th();savep(p,file.path(out_main,"08_stress_episodes.png"),9,6)
}

# Appendix: exposure and signal states
prim<-vx_decomposition$results$CarryPlusCrashControl
p<-ggplot2::ggplot(prim,ggplot2::aes(Date,AppliedExposure))+ggplot2::geom_line(colour="#1F4E79")+ggplot2::labs(title="Primary strategy applied exposure",x=NULL,y="VX exposure")+th();savep(p,file.path(out_app,"A1_exposure.png"))
p<-ggplot2::ggplot(vx_decomposition$panel,ggplot2::aes(Date,CurveSlope))+ggplot2::geom_line(colour="#555555")+ggplot2::geom_hline(yintercept=0,colour="#B22222")+ggplot2::labs(title="VX front-curve slope",x=NULL,y="(F2-F1)/F1")+th();savep(p,file.path(out_app,"A2_curve_slope.png"))
p<-ggplot2::ggplot(vx_decomposition$panel,ggplot2::aes(Date,VRPProxy))+ggplot2::geom_line(colour="#555555")+ggplot2::geom_hline(yintercept=0,colour="#B22222")+ggplot2::labs(title="Variance-risk-premium proxy",x=NULL,y="VIX^2 - RV21^2")+th();savep(p,file.path(out_app,"A3_vrp_proxy.png"))
message("Paper 4 figures generated.")
