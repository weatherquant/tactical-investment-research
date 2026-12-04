source("03_rates_credit_relative_value/R/rates_rv.R")
source("03_rates_credit_relative_value/R/backtest_rates.R")
run_rates_analysis <- function(paper3_data){panel<-build_rates_rv_panel(paper3_data);comparison<-compare_rates_strategies(panel);list(panel=panel,comparison=comparison)}
