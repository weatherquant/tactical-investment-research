# =============================================================================
#
# ADAPTIVE STATISTICAL ARBITRAGE
#
# Main research pipeline
#
# Run from the ROOT of the tactical-investment-research project.
#
# =============================================================================


# -----------------------------------------------------------------------------
# Project paths
# -----------------------------------------------------------------------------

strategy_root <-
  "01_statistical_arbitrage"

strategy_r <-
  file.path(
    strategy_root,
    "R"
  )

output_root <-
  file.path(
    strategy_root,
    "output"
  )


# -----------------------------------------------------------------------------
# Shared research framework
# -----------------------------------------------------------------------------

source(
  "R/utilities/load_framework.R"
)


# -----------------------------------------------------------------------------
# Strategy configuration
# -----------------------------------------------------------------------------

source(
  file.path(
    strategy_root,
    "config.R"
  )
)


# -----------------------------------------------------------------------------
# Statistical-arbitrage modules
# -----------------------------------------------------------------------------

source(
  file.path(
    strategy_r,
    "data.R"
  )
)

source(
  file.path(
    strategy_r,
    "hedge_ratios.R"
  )
)

source(
  file.path(
    strategy_r,
    "diagnostics.R"
  )
)

source(
  file.path(
    strategy_r,
    "signals.R"
  )
)

source(
  file.path(
    strategy_r,
    "backtest.R"
  )
)

source(
  file.path(
    strategy_r,
    "plots.R"
  )
)


# -----------------------------------------------------------------------------
# Required packages
# -----------------------------------------------------------------------------

required_packages <- c(
  "quantmod",
  "xts",
  "zoo",
  "urca",
  "ggplot2",
  "scales",
  "readr"
)


missing_packages <-
  required_packages[
    !vapply(
      required_packages,
      requireNamespace,
      logical(1),
      quietly = TRUE
    )
  ]


if (length(missing_packages) > 0) {
  
  stop(
    paste0(
      "Missing packages: ",
      paste(
        missing_packages,
        collapse = ", "
      ),
      ". Install them before running the analysis."
    )
  )
}


set.seed(
  CONFIG$seed
)


# =============================================================================
# 1. DATA
# =============================================================================


message(
  "1/7 Downloading market data..."
)


prices <-
  get_adjusted_prices(
    
    symbols =
      CONFIG$symbols,
    
    from =
      CONFIG$start_date,
    
    to =
      CONFIG$end_date
  )


# Save research data snapshot

data_output <-
  file.path(
    strategy_root,
    "data",
    "raw"
  )


dir.create(
  data_output,
  recursive = TRUE,
  showWarnings = FALSE
)


price_export <-
  data.frame(
    
    date =
      zoo::index(prices),
    
    as.data.frame(prices)
  )


readr::write_csv(
  
  price_export,
  
  file.path(
    data_output,
    "adjusted_prices.csv"
  )
)


# =============================================================================
# 2. PREPARE SERIES
# =============================================================================


message(
  "2/7 Preparing relative-value series..."
)


log_y <-
  log(
    as.numeric(
      prices[, 1]
    )
  )


log_x <-
  log(
    as.numeric(
      prices[, 2]
    )
  )


# =============================================================================
# 3. HEDGE RATIO ESTIMATION
# =============================================================================


message(
  "3/7 Estimating dynamic hedge ratios..."
)


rolling_model <-
  rolling_ols(
    
    y =
      log_y,
    
    x =
      log_x,
    
    window =
      CONFIG$train_window
  )


kalman_model <-
  kalman_hedge_ratio(
    
    y =
      log_y,
    
    x =
      log_x,
    
    delta =
      CONFIG$kalman_delta,
    
    observation_variance =
      CONFIG$kalman_obs_var
  )


# =============================================================================
# 4. BACKTEST
# =============================================================================


message(
  "4/7 Running strategy backtests..."
)


rolling_backtest <-
  backtest_pair(
    
    prices =
      prices,
    
    alpha =
      rolling_model$alpha,
    
    beta =
      rolling_model$beta,
    
    z_window =
      CONFIG$z_window,
    
    entry_z =
      CONFIG$entry_z,
    
    exit_z =
      CONFIG$exit_z,
    
    stop_z =
      CONFIG$stop_z,
    
    max_holding_days =
      CONFIG$max_holding_days,
    
    one_way_cost_bps =
      CONFIG$one_way_cost_bps
  )


kalman_backtest <-
  backtest_pair(
    
    prices =
      prices,
    
    alpha =
      kalman_model$alpha,
    
    beta =
      kalman_model$beta,
    
    z_window =
      CONFIG$z_window,
    
    entry_z =
      CONFIG$entry_z,
    
    exit_z =
      CONFIG$exit_z,
    
    stop_z =
      CONFIG$stop_z,
    
    max_holding_days =
      CONFIG$max_holding_days,
    
    one_way_cost_bps =
      CONFIG$one_way_cost_bps
  )


# =============================================================================
# 5. STATISTICAL DIAGNOSTICS
# =============================================================================


message(
  "5/7 Running statistical diagnostics..."
)


rolling_spread <-
  rolling_backtest[
    ,
    "spread"
  ]


adf_results <-
  adf_diagnostic(
    rolling_spread
  )


half_life <-
  estimate_half_life(
    rolling_spread
  )


diagnostics <-
  data.frame(
    
    Pair =
      paste(
        CONFIG$symbols,
        collapse = " / "
      ),
    
    ADFStatistic =
      adf_results$ADFStatistic,
    
    ADFCritical5Percent =
      adf_results$CriticalValue5Percent,
    
    EstimatedHalfLifeDays =
      half_life,
    
    Observations =
      NROW(prices)
  )


# =============================================================================
# 6. PERFORMANCE
# =============================================================================


message(
  "6/7 Calculating performance..."
)


rolling_performance <-
  performance_summary(
    rolling_backtest[
      ,
      "net_return"
    ],
    annualisation =
      CONFIG$annualisation
  )


rolling_performance$Model <-
  "Rolling OLS"


kalman_performance <-
  performance_summary(
    kalman_backtest[
      ,
      "net_return"
    ],
    annualisation =
      CONFIG$annualisation
  )


kalman_performance$Model <-
  "Kalman"


performance <-
  rbind(
    rolling_performance,
    kalman_performance
  )


performance <-
  performance[
    ,
    c(
      "Model",
      setdiff(
        names(performance),
        "Model"
      )
    )
  ]


# Add turnover

performance$AverageDailyTurnover <-
  c(
    
    mean(
      rolling_backtest[
        ,
        "turnover"
      ],
      na.rm = TRUE
    ),
    
    mean(
      kalman_backtest[
        ,
        "turnover"
      ],
      na.rm = TRUE
    )
  )


# -----------------------------------------------------------------------------
# Save tables
# -----------------------------------------------------------------------------

table_directory <-
  file.path(
    output_root,
    "tables"
  )


dir.create(
  table_directory,
  recursive = TRUE,
  showWarnings = FALSE
)


readr::write_csv(
  
  performance,
  
  file.path(
    table_directory,
    "performance_summary.csv"
  )
)


readr::write_csv(
  
  diagnostics,
  
  file.path(
    table_directory,
    "statistical_diagnostics.csv"
  )
)


# =============================================================================
# 7. GRAPHICS
# =============================================================================


message(
  "7/7 Producing research graphics..."
)


plot_research_outputs(
  
  backtest =
    rolling_backtest,
  
  symbols =
    CONFIG$symbols,
  
  output_directory =
    file.path(
      output_root,
      "figures",
      "rolling_ols"
    )
)


plot_research_outputs(
  
  backtest =
    kalman_backtest,
  
  symbols =
    CONFIG$symbols,
  
  output_directory =
    file.path(
      output_root,
      "figures",
      "kalman"
    )
)


# =============================================================================
# SAVE COMPLETE RESEARCH OBJECT
# =============================================================================


saveRDS(
  
  list(
    
    config =
      CONFIG,
    
    prices =
      prices,
    
    rolling_model =
      rolling_model,
    
    kalman_model =
      kalman_model,
    
    rolling_backtest =
      rolling_backtest,
    
    kalman_backtest =
      kalman_backtest,
    
    performance =
      performance,
    
    diagnostics =
      diagnostics
  ),
  
  file.path(
    output_root,
    "research_results.rds"
  )
)


# =============================================================================
# CONSOLE SUMMARY
# =============================================================================


cat(
  "\n",
  "============================================================\n",
  " ADAPTIVE STATISTICAL ARBITRAGE\n",
  "============================================================\n\n",
  sep = ""
)


cat(
  "Pair: ",
  paste(
    CONFIG$symbols,
    collapse = " / "
  ),
  "\n\n",
  sep = ""
)


print(
  performance,
  row.names = FALSE
)


cat(
  "\nStatistical diagnostics:\n\n"
)


print(
  diagnostics,
  row.names = FALSE
)


cat(
  "\nAnalysis complete.\n",
  "\nOutputs written to:\n",
  output_root,
  "\n\n",
  sep = ""
)