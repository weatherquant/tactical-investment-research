# Paper 2 strategy runner. Assumes commodity_data exists from build_data_layer.R.
source("02_commodity_curve_momentum/R/carry.R")
source("02_commodity_curve_momentum/R/momentum.R")
source("02_commodity_curve_momentum/R/curve_momentum.R")
source("02_commodity_curve_momentum/R/signals.R")
source("02_commodity_curve_momentum/R/portfolio.R")
source("02_commodity_curve_momentum/R/backtest.R")

run_commodity_strategy <- function(commodity_data,
                                   agreement_filter = FALSE,
                                   one_way_cost_bps = 2) {
  panel <- commodity_data$panel
  universe <- commodity_data$universe
  carry <- calculate_carry_signal(panel)
  momentum <- calculate_momentum_signal(panel)
  curve <- calculate_curve_momentum(carry)
  signals <- combine_signals(carry, momentum, curve)
  positions <- construct_positions(signals, panel, universe, agreement_filter =
                                     agreement_filter)
  bt <- backtest_commodity_portfolio(positions, one_way_cost_bps)
  list(
    carry = carry,
    momentum = momentum,
    curve_momentum = curve,
    signals = signals,
    positions = positions,
    backtest = bt,
    performance = performance_stats(bt$daily$NetReturn)
  )
}

compare_commodity_strategies <- function(commodity_data, one_way_cost_bps = 2) {
  panel <-
    commodity_data$panel
  
  universe <-
    commodity_data$universe
  
  carry <-
    calculate_carry_signal(panel)
  
  momentum <-
    calculate_momentum_signal(panel)
  
  curve <-
    calculate_curve_momentum(carry)
  
  base_signals <-
    combine_signals(carry, momentum, curve)
  
  specifications <-
    list(
      Carry =
        list(type = "carry", agreement = FALSE),
      
      Momentum =
        list(type = "momentum", agreement = FALSE),
      
      CurveMomentum =
        list(type = "curve_momentum", agreement = FALSE),
      
      CurveReversal =
        list(type = "curve_reversal", agreement = FALSE),
      
      CarryCurveReversal =
        list(type = "carry_curve_reversal", agreement = FALSE),
      
      CarryCurveReversalMomentum =
        list(type = "carry_curve_reversal_momentum", agreement = FALSE),
      
      Combined =
        list(type = "combined", agreement = FALSE),
      
      CombinedAgreement =
        list(type = "combined", agreement = TRUE)
    )
  
  results <-
    list()
  
  performance <-
    list()
  
  for (strategy_name in
       names(specifications)) {
    specification <-
      specifications[[strategy_name]]
    
    strategy_signals <-
      select_strategy_signal(signal_data =
                               base_signals, strategy =
                               specification$type)
    
    positions <-
      construct_positions(
        signal_data =
          strategy_signals,
        panel =
          panel,
        universe =
          universe,
        agreement_filter =
          specification$agreement
      )
    
    backtest <-
      backtest_commodity_portfolio(position_data =
                                     positions, one_way_cost_bps =
                                     one_way_cost_bps)
    
    stats <-
      performance_stats(backtest$daily$NetReturn)
    
    stats$Strategy <-
      strategy_name
    
    stats$AverageTurnover <-
      mean(backtest$daily$Turnover, na.rm = TRUE)
    
    stats$AverageGrossExposure <-
      mean(backtest$daily$GrossExposure, na.rm = TRUE)
    
    stats$MaximumAbsoluteNetExposure <-
      max(abs(backtest$daily$NetExposure), na.rm = TRUE)
    
    results[[strategy_name]] <-
      list(signals =
             strategy_signals,
           positions =
             positions,
           backtest =
             backtest)
    
    performance[[strategy_name]] <-
      stats
  }
  
  performance_table <-
    do.call(rbind, performance)
  
  rownames(performance_table) <-
    NULL
  
  performance_table <-
    performance_table[, c(
      "Strategy",
      "CAGR",
      "AnnualisedVolatility",
      "Sharpe",
      "MaximumDrawdown",
      "AverageTurnover",
      "AverageGrossExposure",
      "MaximumAbsoluteNetExposure",
      "Observations"
    )]
  
  list(performance =
         performance_table,
       results =
         results,
       base_signals =
         base_signals)
}

run_seed_robustness <- function(base_config,
                                seeds = 1:100,
                                one_way_cost_bps = 2) {
  results <-
    vector(mode = "list", length = length(seeds))
  
  for (i in seq_along(seeds)) {
    seed_config <-
      base_config
    
    seed_config$data_mode <-
      "synthetic"
    
    seed_config$synthetic_seed <-
      as.integer(seeds[i])
    
    universe <-
      commodity_universe()
    
    panel <-
      simulate_synthetic_curves(universe = universe, config = seed_config)
    
    simulated_data <-
      list(panel = panel,
           universe = universe,
           config = seed_config)
    
    comparison <-
      compare_commodity_strategies(commodity_data = simulated_data, one_way_cost_bps = one_way_cost_bps)
    
    performance <-
      comparison$performance
    
    performance$Seed <-
      seeds[i]
    
    results[[i]] <-
      performance
    
    message("Completed seed ", i, "/", length(seeds))
  }
  
  combined <-
    do.call(rbind, results)
  
  rownames(combined) <-
    NULL
  
  summary_table <-
    do.call(rbind, lapply(split(combined, combined$Strategy), function(x) {
      data.frame(
        Strategy = x$Strategy[1],
        Simulations = nrow(x),
        PositiveCAGRRate = mean(x$CAGR > 0, na.rm = TRUE),
        MedianCAGR = median(x$CAGR, na.rm = TRUE),
        MeanCAGR = mean(x$CAGR, na.rm = TRUE),
        CAGR10Percentile = unname(quantile(x$CAGR, 0.10, na.rm = TRUE)),
        CAGR90Percentile = unname(quantile(x$CAGR, 0.90, na.rm = TRUE)),
        MedianSharpe = median(x$Sharpe, na.rm = TRUE),
        Sharpe10Percentile = unname(quantile(x$Sharpe, 0.10, na.rm = TRUE)),
        MedianMaximumDrawdown = median(x$MaximumDrawdown, na.rm = TRUE),
        WorstMaximumDrawdown = min(x$MaximumDrawdown, na.rm = TRUE),
        MedianTurnover = median(x$AverageTurnover, na.rm = TRUE),
        stringsAsFactors = FALSE
      )
    }))
  
  rownames(summary_table) <-
    NULL
  
  list(simulations = combined, summary = summary_table)
}
