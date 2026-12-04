# Paper 2 publication charts. Run after commodity_data, strategy_comparison,
# seed_robustness and ccr_attribution exist in the R session.
req <- c("ggplot2","scales")
miss <- req[!vapply(req,requireNamespace,logical(1),quietly=TRUE)]
if(length(miss)) stop("Missing packages: ",paste(miss,collapse=", "))
main_dir <- "02_commodity_curve_momentum/output/figures/main"
app_dir <- "02_commodity_curve_momentum/output/figures/appendix"
dir.create(main_dir,recursive=TRUE,showWarnings=FALSE); dir.create(app_dir,recursive=TRUE,showWarnings=FALSE)
th <- function() ggplot2::theme_minimal(base_size=11)+ggplot2::theme(plot.title=ggplot2::element_text(face="bold"),legend.position="bottom",panel.grid.minor=ggplot2::element_blank())
savep <- function(p,f,w=9,h=5.5) ggplot2::ggsave(f,p,width=w,height=h,dpi=220)

# Main 1: representative WTI curve states
wti <- commodity_data$panel[commodity_data$panel$Symbol=="WTI",]
sample_dates <- unique(wti$Date)[round(seq(1,length(unique(wti$Date)),length.out=6))]
x <- wti[wti$Date %in% sample_dates,]; x$DateLabel <- format(x$Date,"%Y-%m-%d")
p <- ggplot2::ggplot(x,ggplot2::aes(Contract,Settlement,colour=DateLabel,group=DateLabel))+ggplot2::geom_line()+ggplot2::geom_point()+ggplot2::labs(title="Representative synthetic WTI futures curves",subtitle="Controlled three-point term structures across selected dates",x="Contract rank",y="Synthetic settlement",colour="Date")+th()
savep(p,file.path(main_dir,"01_wti_curve_states.png"))

# Main 2: strategy comparison
perf <- strategy_comparison$performance
p <- ggplot2::ggplot(perf,ggplot2::aes(reorder(Strategy,Sharpe),Sharpe,fill=Sharpe>0))+ggplot2::geom_col(show.legend=FALSE)+ggplot2::coord_flip()+ggplot2::geom_hline(yintercept=0)+ggplot2::scale_fill_manual(values=c("TRUE"="#166534","FALSE"="#B22222"))+ggplot2::labs(title="Synthetic strategy comparison",x=NULL,y="Sharpe ratio")+th()
savep(p,file.path(main_dir,"02_strategy_comparison.png"))

# Main 3: CCR NAV and drawdown
ccr <- strategy_comparison$results[["CarryCurveReversal"]]$backtest$daily
ccr$NAV <- cumprod(1+ccr$NetReturn); ccr$Drawdown <- ccr$NAV/cummax(ccr$NAV)-1
p <- ggplot2::ggplot(ccr,ggplot2::aes(Date,NAV))+ggplot2::geom_line(colour="#1F4E79")+ggplot2::labs(title="Carry-Conditioned Curve Reversal NAV",subtitle="Single fixed-seed synthetic experiment",x=NULL,y="Growth of $1")+th()
savep(p,file.path(main_dir,"03_ccr_nav.png"))
p <- ggplot2::ggplot(ccr,ggplot2::aes(Date,Drawdown))+ggplot2::geom_area(fill="#8B1A1A",alpha=.8)+ggplot2::scale_y_continuous(labels=scales::label_percent())+ggplot2::labs(title="Carry-Conditioned Curve Reversal drawdown",x=NULL,y=NULL)+th()
savep(p,file.path(main_dir,"04_ccr_drawdown.png"))

# Main 4/5: seed distributions
sim <- seed_robustness$simulations
sel <- sim[sim$Strategy %in% c("CarryCurveReversal","CarryCurveReversalMomentum","Carry","Momentum"),]
p <- ggplot2::ggplot(sel,ggplot2::aes(CAGR,fill=Strategy))+ggplot2::geom_density(alpha=.25)+ggplot2::scale_x_continuous(labels=scales::label_percent())+ggplot2::labs(title="CAGR distribution across 100 synthetic histories",x="CAGR",y="Density",fill=NULL)+th()
savep(p,file.path(main_dir,"05_seed_cagr_distribution.png"))
p <- ggplot2::ggplot(sel,ggplot2::aes(Sharpe,fill=Strategy))+ggplot2::geom_density(alpha=.25)+ggplot2::labs(title="Sharpe distribution across 100 synthetic histories",x="Sharpe ratio",y="Density",fill=NULL)+th()
savep(p,file.path(main_dir,"06_seed_sharpe_distribution.png"))

# Main 6: sector attribution
s <- ccr_attribution$sector
p <- ggplot2::ggplot(s,ggplot2::aes(reorder(Sector,Sharpe),Sharpe,fill=Sector))+ggplot2::geom_col(show.legend=FALSE)+ggplot2::coord_flip()+ggplot2::labs(title="Sector attribution",subtitle="Carry-Conditioned Curve Reversal",x=NULL,y="Sector Sharpe")+th()
savep(p,file.path(main_dir,"07_sector_attribution.png"))

# Main 7: subperiod performance
sp <- ccr_attribution$subperiod
p <- ggplot2::ggplot(sp,ggplot2::aes(Period,CAGR,fill=Period))+ggplot2::geom_col(show.legend=FALSE)+ggplot2::scale_y_continuous(labels=scales::label_percent())+ggplot2::labs(title="Subperiod performance",subtitle="Fixed-seed controlled experiment",x=NULL,y="CAGR")+th()
savep(p,file.path(main_dir,"08_subperiod_performance.png"))

# Appendix 1: commodity attribution
ca <- ccr_attribution$commodity
p <- ggplot2::ggplot(ca,ggplot2::aes(reorder(Symbol,NetContribution),NetContribution,fill=NetContribution>0))+ggplot2::geom_col(show.legend=FALSE)+ggplot2::coord_flip()+ggplot2::scale_fill_manual(values=c("TRUE"="#166534","FALSE"="#B22222"))+ggplot2::labs(title="Commodity-level net contribution",x=NULL,y="Cumulative net contribution")+th()
savep(p,file.path(app_dir,"A1_commodity_attribution.png"))

# Appendix 2: turnover
p <- ggplot2::ggplot(perf,ggplot2::aes(reorder(Strategy,AverageTurnover),AverageTurnover))+ggplot2::geom_col(fill="#6A3D9A")+ggplot2::coord_flip()+ggplot2::scale_y_continuous(labels=scales::label_percent())+ggplot2::labs(title="Average daily turnover by strategy",x=NULL,y="Turnover")+th()
savep(p,file.path(app_dir,"A2_strategy_turnover.png"))

# Appendix 3: signal correlations
sig <- strategy_comparison$base_signals
cm <- cor(sig[,c("CarryZ","MomentumZ","CurveMomentumZ")],use="pairwise.complete.obs")
cl <- as.data.frame(as.table(cm)); names(cl)<-c("Signal1","Signal2","Correlation")
p <- ggplot2::ggplot(cl,ggplot2::aes(Signal1,Signal2,fill=Correlation))+ggplot2::geom_tile(colour="white")+ggplot2::geom_text(ggplot2::aes(label=sprintf("%.2f",Correlation)))+ggplot2::scale_fill_gradient2(low="#B22222",mid="white",high="#166534",midpoint=0,limits=c(-1,1))+ggplot2::labs(title="Signal correlation matrix",x=NULL,y=NULL)+th()
savep(p,file.path(app_dir,"A3_signal_correlations.png"),7,6)

# Appendix 4: exposure
p <- ggplot2::ggplot(ccr,ggplot2::aes(Date,GrossExposure))+ggplot2::geom_line(colour="#1F4E79")+ggplot2::labs(title="Gross portfolio exposure",x=NULL,y="Gross exposure")+th()
savep(p,file.path(app_dir,"A4_gross_exposure.png"))
p <- ggplot2::ggplot(ccr,ggplot2::aes(Date,NetExposure))+ggplot2::geom_line(colour="#B22222")+ggplot2::labs(title="Net portfolio exposure",subtitle="Cross-sectional neutrality maintained to numerical precision",x=NULL,y="Net exposure")+th()
savep(p,file.path(app_dir,"A5_net_exposure.png"))

# Appendix 6: seed drawdowns
p <- ggplot2::ggplot(sel,ggplot2::aes(MaximumDrawdown,fill=Strategy))+ggplot2::geom_density(alpha=.25)+ggplot2::scale_x_continuous(labels=scales::label_percent())+ggplot2::labs(title="Maximum-drawdown distribution across synthetic histories",x="Maximum drawdown",y="Density",fill=NULL)+th()
savep(p,file.path(app_dir,"A6_seed_drawdowns.png"))
message("Paper 2 figures written to ",dirname(main_dir))
