source("03_rates_credit_relative_value/R/rates_rv.R")
source("03_rates_credit_relative_value/R/rates_signals.R")
source("03_rates_credit_relative_value/R/rates_decomposition_backtest.R")
run_rates_decomposition <- function(paper3_data, costs=rates_credit_config$one_way_cost_bps) {
  base <- build_rates_rv_panel(paper3_data)
  compare_rates_signal_decomposition(base,costs)
}
