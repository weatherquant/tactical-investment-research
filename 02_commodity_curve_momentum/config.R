# =============================================================================
# PAPER 2 CONFIGURATION
# Commodity Curve Carry & Momentum
# =============================================================================

commodity_config <- list(
  data_mode = "synthetic",              # empirical | hybrid | synthetic
  start_date = as.Date("2006-01-03"),
  end_date = Sys.Date(),
  contracts = 1:3,
  synthetic_seed = 20261202L,
  minimum_history_days = 750L,
  minimum_curve_contracts = 2L,
  api_key_env = "NASDAQ_DATA_LINK_API_KEY",
  cache_downloads = TRUE,
  overwrite_cache = FALSE,
  paths = list(
    raw = "02_commodity_curve_momentum/data/raw",
    processed = "02_commodity_curve_momentum/data/processed",
    synthetic = "02_commodity_curve_momentum/data/synthetic",
    tables = "02_commodity_curve_momentum/output/tables"
  )
)

validate_commodity_config <- function(config = commodity_config) {
  stopifnot(is.list(config))
  if (!config$data_mode %in% c("empirical", "hybrid", "synthetic")) {
    stop("data_mode must be empirical, hybrid, or synthetic.")
  }
  if (as.Date(config$start_date) >= as.Date(config$end_date)) {
    stop("start_date must precede end_date.")
  }
  if (length(config$contracts) < 2L || any(config$contracts < 1L)) {
    stop("At least two positive contract ranks are required.")
  }
  invisible(TRUE)
}
