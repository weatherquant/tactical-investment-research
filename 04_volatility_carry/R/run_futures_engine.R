source("04_volatility_carry/R/futures_pnl.R")
run_vx_futures_engine <- function(volatility_data,roll_dte=5L) {
  execution <- build_vx_execution_panel(volatility_data,roll_dte=roll_dte)
  pnl <- build_vx_contract_returns(execution,volatility_data$futures)
  diagnostics <- vx_engine_diagnostics(pnl)
  list(execution=execution,pnl=pnl,diagnostics=diagnostics)
}
