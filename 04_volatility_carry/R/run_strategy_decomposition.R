source("04_volatility_carry/R/strategy_signals.R")
source("04_volatility_carry/R/strategy_backtest.R")
run_frozen_vx_decomposition <- function(vx_engine,target_vol=0.10,max_abs_exposure=1,one_way_cost_bps=2) {
  compare_frozen_vx_strategies(vx_engine,target_vol,max_abs_exposure,one_way_cost_bps)
}
