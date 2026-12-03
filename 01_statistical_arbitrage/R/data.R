# =============================================================================
# DATA
# Adaptive Statistical Arbitrage
# =============================================================================

get_adjusted_prices <- function(symbols,
                                from,
                                to) {
  
  env <- new.env()
  
  quantmod::getSymbols(
    Symbols = symbols,
    src = "yahoo",
    from = from,
    to = to,
    auto.assign = TRUE,
    env = env,
    warnings = FALSE
  )
  
  prices <- do.call(
    merge,
    lapply(
      symbols,
      function(symbol) {
        quantmod::Ad(env[[symbol]])
      }
    )
  )
  
  colnames(prices) <- symbols
  
  prices <- stats::na.omit(prices)
  
  if (NROW(prices) < 300L) {
    stop("Insufficient overlapping price history.")
  }
  
  prices
}
