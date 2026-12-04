# =============================================================================
# COMMODITY UNIVERSE
# =============================================================================

commodity_universe <- function() {
  data.frame(
    symbol = c("WTI", "BRENT", "NATGAS", "RBOB", "ULSD",
               "CORN", "WHEAT", "SOYBEANS",
               "SUGAR", "COFFEE", "COCOA", "COTTON",
               "GOLD", "COPPER"),
    name = c("WTI Crude Oil", "Brent Crude Oil", "Henry Hub Natural Gas",
             "RBOB Gasoline", "ULSD Heating Oil", "Corn", "CBOT Wheat",
             "Soybeans", "Sugar No. 11", "Coffee C", "Cocoa", "Cotton No. 2",
             "Gold", "Copper"),
    sector = c(rep("Energy", 5), rep("Grains", 3), rep("Softs", 4), rep("Metals", 2)),
    exchange = c("NYMEX", "ICE", "NYMEX", "NYMEX", "NYMEX",
                 "CBOT", "CBOT", "CBOT", "ICE", "ICE", "ICE", "ICE",
                 "COMEX", "COMEX"),
    root = c("CL", "B", "NG", "RB", "HO", "C", "W", "S",
             "SB", "KC", "CC", "CT", "GC", "HG"),
    # Candidate CHRIS prefixes. Availability is tested at runtime; failures are
    # reported and never silently relabelled as empirical observations.
    nasdaq_prefix = c("CHRIS/CME_CL", "CHRIS/ICE_B", "CHRIS/CME_NG",
                      "CHRIS/CME_RB", "CHRIS/CME_HO", "CHRIS/CME_C",
                      "CHRIS/CME_W", "CHRIS/CME_S", "CHRIS/ICE_SB",
                      "CHRIS/ICE_KC", "CHRIS/ICE_CC", "CHRIS/ICE_CT",
                      "CHRIS/CME_GC", "CHRIS/CME_HG"),
    contract_multiplier = c(1000, 1000, 10000, 42000, 42000,
                            5000, 5000, 5000, 112000, 37500, 10, 50000,
                            100, 25000),
    price_unit = c("USD/barrel", "USD/barrel", "USD/MMBtu", "USD/gallon",
                   "USD/gallon", "US cents/bushel", "US cents/bushel",
                   "US cents/bushel", "US cents/pound", "US cents/pound",
                   "USD/metric tonne", "US cents/pound", "USD/troy ounce",
                   "USD/pound"),
    synthetic_base_price = c(70, 72, 4.0, 2.2, 2.4, 450, 600, 1100,
                             18, 170, 2400, 75, 1800, 4.0),
    annual_volatility = c(0.38, 0.35, 0.65, 0.40, 0.37, 0.28, 0.30, 0.25,
                          0.32, 0.35, 0.38, 0.28, 0.18, 0.30),
    carry_mean = c(0.01, 0.01, -0.02, 0.00, 0.00, -0.01, -0.01, -0.005,
                   -0.015, -0.01, -0.01, -0.01, 0.005, -0.005),
    carry_persistence = c(0.985, 0.985, 0.975, 0.98, 0.98, 0.99, 0.99, 0.99,
                          0.985, 0.985, 0.985, 0.985, 0.995, 0.99),
    seasonal_amplitude = c(0.01, 0.005, 0.07, 0.025, 0.02, 0.035, 0.03, 0.025,
                           0.03, 0.035, 0.03, 0.025, 0.002, 0.005),
    stringsAsFactors = FALSE
  )
}

validate_commodity_universe <- function(universe = commodity_universe()) {
  required <- c("symbol", "sector", "nasdaq_prefix", "synthetic_base_price",
                "annual_volatility", "carry_mean", "carry_persistence",
                "seasonal_amplitude")
  missing <- setdiff(required, names(universe))
  if (length(missing)) stop("Universe is missing: ", paste(missing, collapse = ", "))
  if (anyDuplicated(universe$symbol)) stop("Commodity symbols must be unique.")
  if (any(universe$synthetic_base_price <= 0)) stop("Base prices must be positive.")
  if (any(universe$annual_volatility <= 0)) stop("Volatilities must be positive.")
  invisible(TRUE)
}
