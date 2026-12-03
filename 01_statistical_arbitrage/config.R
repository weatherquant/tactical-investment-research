CONFIG <- list(
  symbols = c("XOM", "CVX"),
  market_symbol = "SPY",
  start_date = as.Date("2010-01-01"),
  end_date = Sys.Date(),
  train_window = 252L,
  z_window = 60L,
  entry_z = 2.0,
  exit_z = 0.5,
  stop_z = 4.0,
  max_holding_days = 40L,
  one_way_cost_bps = 5,
  kalman_delta = 1e-5,
  kalman_obs_var = 1e-3,
  annualisation = 252,
  seed = 42L
)
