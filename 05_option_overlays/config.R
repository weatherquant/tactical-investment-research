option_overlay_config <- list(
  start_date = as.Date("2007-01-03"),
  end_date = Sys.Date(),
  cboe_indices = c(
    BXM  = "Cboe S&P 500 BuyWrite Index",
    PUT  = "Cboe S&P 500 PutWrite Index",
    PPUT = "Cboe S&P 500 5% Put Protection Index",
    CLL  = "Cboe S&P 500 95-110 Collar Index",
    CLLZ = "Cboe S&P 500 Zero-Cost Put Spread Collar Index",
    BXY  = "Cboe S&P 500 2% OTM BuyWrite Index",
    BXMD = "Cboe S&P 500 30-Delta BuyWrite Index"
  ),
  cboe_url = function(symbol) paste0(
    "https://cdn.cboe.com/api/global/us_indices/daily_prices/",
    symbol,
    "_History.csv"
  ),
  equity_symbol = "SPY",
  paths = list(
    raw = "05_option_overlays/data/raw",
    cboe_raw = "05_option_overlays/data/raw/cboe_indices",
    processed = "05_option_overlays/data/processed",
    tables = "05_option_overlays/output/tables"
  )
)
