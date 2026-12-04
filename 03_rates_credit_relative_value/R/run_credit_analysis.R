source("03_rates_credit_relative_value/R/rates_rv.R")
source("03_rates_credit_relative_value/R/credit_rv.R")
source("03_rates_credit_relative_value/R/credit_backtest.R")
run_credit_analysis <- function(paper3_data,costs=rates_credit_config$one_way_cost_bps){panel<-build_credit_rv_panel(paper3_data);comparison<-compare_credit_strategies(panel,costs);list(panel=panel,comparison=comparison)}
