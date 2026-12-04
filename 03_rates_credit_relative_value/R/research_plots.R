# Paper 3 publication figures.
# Requires: rates_decomposition, credit_analysis, credit_robustness.
req <- c("ggplot2","scales")
missing <- req[!vapply(req,requireNamespace,logical(1),quietly=TRUE)]
if(length(missing)) stop("Missing packages: ",paste(missing,collapse=", "))
main_dir <- "03_rates_credit_relative_value/output/figures/main"
app_dir <- "03_rates_credit_relative_value/output/figures/appendix"
dir.create(main_dir,recursive=TRUE,showWarnings=FALSE);dir.create(app_dir,recursive=TRUE,showWarnings=FALSE)
th <- function() ggplot2::theme_minimal(base_size=11)+ggplot2::theme(plot.title=ggplot2::element_text(face="bold"),panel.grid.minor=ggplot2::element_blank(),legend.position="bottom")
savep <- function(p,f,w=9,h=5.5) ggplot2::ggsave(f,p,width=w,height=h,dpi=220)

# 1 Rates decomposition
r <- rates_decomposition$performance
p <- ggplot2::ggplot(r,ggplot2::aes(reorder(Strategy,Sharpe),Sharpe,fill=Sharpe>0))+ggplot2::geom_col(show.legend=FALSE)+ggplot2::coord_flip()+ggplot2::geom_hline(yintercept=0)+ggplot2::scale_fill_manual(values=c("TRUE"="#166534","FALSE"="#B22222"))+ggplot2::labs(title="Treasury ETF relative-value signal decomposition",subtitle="Net of leg-level transaction costs",x=NULL,y="Sharpe ratio")+th()
savep(p,file.path(main_dir,"01_rates_signal_decomposition.png"),10,6.5)

# 2 Credit comparison
c <- credit_analysis$comparison$performance
p <- ggplot2::ggplot(c,ggplot2::aes(reorder(Strategy,Sharpe),Sharpe,fill=Sharpe>0))+ggplot2::geom_col(show.legend=FALSE)+ggplot2::coord_flip()+ggplot2::geom_hline(yintercept=0)+ggplot2::scale_fill_manual(values=c("TRUE"="#166534","FALSE"="#B22222"))+ggplot2::labs(title="Credit ETF relative-value signal decomposition",subtitle="HYG/LQD and LQD/IEF specifications",x=NULL,y="Sharpe ratio")+th()
savep(p,file.path(main_dir,"02_credit_signal_decomposition.png"),10,6)

# 3 Monthly IG NAV
m <- credit_robustness$variants$MonthlySignal
m$NAV <- cumprod(1+ifelse(is.finite(m$NetReturn),m$NetReturn,0))
m$Drawdown <- m$NAV/cummax(m$NAV)-1
p <- ggplot2::ggplot(m,ggplot2::aes(Date,NAV))+ggplot2::geom_line(colour="#1F4E79")+ggplot2::labs(title="Investment-grade value + improvement overlay",subtitle="Monthly signal implementation, LQD/IEF",x=NULL,y="Growth of $1")+th()
savep(p,file.path(main_dir,"03_ig_monthly_nav.png"))
p <- ggplot2::ggplot(m,ggplot2::aes(Date,Drawdown))+ggplot2::geom_area(fill="#8B1A1A",alpha=.8)+ggplot2::scale_y_continuous(labels=scales::label_percent())+ggplot2::labs(title="Investment-grade overlay drawdown",x=NULL,y=NULL)+th()
savep(p,file.path(main_dir,"04_ig_monthly_drawdown.png"))

# 4 Robustness variants
rob <- credit_robustness$summary
p <- ggplot2::ggplot(rob,ggplot2::aes(reorder(Variant,Sharpe),Sharpe,fill=Variant))+ggplot2::geom_col(show.legend=FALSE)+ggplot2::coord_flip()+ggplot2::labs(title="Investment-grade implementation robustness",x=NULL,y="Sharpe ratio")+th()
savep(p,file.path(main_dir,"05_ig_robustness.png"))

# 5 Calendar year
cy <- credit_robustness$calendar_year
p <- ggplot2::ggplot(cy[is.finite(cy$CAGR),],ggplot2::aes(Year,CAGR,fill=CAGR>0))+ggplot2::geom_col(show.legend=FALSE)+ggplot2::scale_y_continuous(labels=scales::label_percent())+ggplot2::scale_fill_manual(values=c("TRUE"="#166534","FALSE"="#B22222"))+ggplot2::labs(title="Investment-grade baseline by calendar year",x=NULL,y="CAGR")+th()
savep(p,file.path(main_dir,"06_ig_calendar_year.png"))

# 6 Leave-one-quarter-out
lo <- credit_robustness$leave_one_quarter_out
p <- ggplot2::ggplot(lo,ggplot2::aes(ExcludedQuarter,Sharpe))+ggplot2::geom_col(fill="#6A3D9A")+ggplot2::coord_flip()+ggplot2::labs(title="Leave-one-quarter-out sensitivity",subtitle="Baseline daily investment-grade specification",x="Excluded quarter",y="Sharpe ratio")+th()
savep(p,file.path(main_dir,"07_leave_one_quarter_out.png"),9,6)

# Appendix exposures
p <- ggplot2::ggplot(m,ggplot2::aes(Date,GrossExposure))+ggplot2::geom_line(colour="#1F4E79")+ggplot2::labs(title="Monthly IG strategy gross exposure",x=NULL,y="Gross exposure")+th()
savep(p,file.path(app_dir,"A1_ig_gross_exposure.png"))
p <- ggplot2::ggplot(m,ggplot2::aes(Date,Turnover))+ggplot2::geom_line(colour="#A6611A")+ggplot2::labs(title="Monthly IG strategy turnover",x=NULL,y="Turnover")+th()
savep(p,file.path(app_dir,"A2_ig_turnover.png"))

# Appendix credit signals
cp <- credit_analysis$panel
long <- rbind(data.frame(Date=cp$Date,Signal="IG OAS value",Z=cp$Z_IG_Value),data.frame(Date=cp$Date,Signal="IG improvement",Z=cp$Z_IG_Improvement),data.frame(Date=cp$Date,Signal="Combined",Z=cp$Z_IG_ValueImprovement))
p <- ggplot2::ggplot(long,ggplot2::aes(Date,Z,colour=Signal))+ggplot2::geom_line()+ggplot2::geom_hline(yintercept=0,colour="grey50")+ggplot2::labs(title="Investment-grade credit signals",x=NULL,y="Standardised signal",colour=NULL)+th()
savep(p,file.path(app_dir,"A3_ig_signals.png"))
message("Paper 3 publication figures generated.")
