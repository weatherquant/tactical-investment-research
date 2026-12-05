volatility_config <- list(
  start_date = as.Date("2013-01-02"),
  end_date = Sys.Date(),
  futures_product = "VX",
  equity_symbol = "SPY",
  cboe_index_urls = c(
    VIX = "https://cdn.cboe.com/api/global/us_indices/daily_prices/VIX_History.csv",
    VIX9D = "https://cdn.cboe.com/api/global/us_indices/daily_prices/VIX9D_History.csv",
    VIX3M = "https://cdn.cboe.com/api/global/us_indices/daily_prices/VIX3M_History.csv",
    VVIX = "https://cdn.cboe.com/api/global/us_indices/daily_prices/VVIX_History.csv"
  ),
  settlement_url = "https://www.cboe.com/us/futures/market_statistics/settlement/csv/?dt=",
  request_pause_seconds = 0.15,
  max_settlement_dates_per_run = 250L,
  paths = list(
    raw = "04_volatility_carry/data/raw",
    settlement_cache = "04_volatility_carry/data/raw/cboe_settlements",
    processed = "04_volatility_carry/data/processed",
    tables = "04_volatility_carry/output/tables"
  )
)
