rates_credit_config <- list(
  start_date = as.Date("2007-04-04"),
  end_date = Sys.Date(),
  etfs = c("SHY","IEF","TLT","LQD","HYG"),
  stooq_symbols = c(SHY="shy.us", IEF="ief.us", TLT="tlt.us", LQD="lqd.us", HYG="hyg.us"),
  treasury_series = c(DGS2=2, DGS5=5, DGS10=10, DGS30=30),
  credit_series = c(IG_OAS="BAMLC0A0CM", HY_OAS="BAMLH0A0HYM2"),
  current_duration = c(SHY=1.83, IEF=6.93, TLT=14.87, LQD=7.56, HYG=3.14),
  one_way_cost_bps = c(SHY=1, IEF=1, TLT=1, LQD=2, HYG=3),
  paths=list(raw="03_rates_credit_relative_value/data/raw",processed="03_rates_credit_relative_value/data/processed",tables="03_rates_credit_relative_value/output/tables")
)
