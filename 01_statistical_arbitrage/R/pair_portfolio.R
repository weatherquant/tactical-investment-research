# =============================================================================
# PAIR PORTFOLIO CONSTRUCTION
# Adaptive Statistical Arbitrage
#
# Purpose:
#   Combine preselected pair strategies into transparent portfolios without
#   using validation-period performance to select winners.
#
# Portfolios:
#   1. Equal-weight pair portfolio
#   2. Formation-risk inverse-volatility portfolio
# =============================================================================

# -----------------------------------------------------------------------------
# Extract and merge pair-level return series
# -----------------------------------------------------------------------------

collect_pair_returns <- function(pair_results,
                                 return_column = "net_return",
                                 fill_missing = 0) {
  
  return_series <- list()
  pair_names <- character()
  
  for (result in pair_results) {
    
    if (
      is.null(result$backtest) ||
      is.null(result$performance)
    ) {
      next
    }
    
    if (!return_column %in% colnames(result$backtest)) {
      stop(
        paste0(
          "Backtest does not contain column: ",
          return_column
        )
      )
    }
    
    pair_name <-
      as.character(
        result$performance$Pair[1]
      )
    
    # Keep the original xts object and select one column
    # without rebuilding the time index.
    series <-
      result$backtest[
        ,
        return_column,
        drop = FALSE
      ]
    
    temporary_name <-
      paste0(
        "Pair_",
        length(return_series) + 1L
      )
    
    colnames(series) <-
      temporary_name
    
    return_series[[temporary_name]] <-
      series
    
    pair_names <-
      c(
        pair_names,
        pair_name
      )
  }
  
  if (length(return_series) == 0L) {
    stop(
      "No valid pair return series were supplied."
    )
  }
  
  # Start with the first genuine xts series.
  merged <-
    return_series[[1]]
  
  # Merge subsequent series by their existing Date indexes.
  if (length(return_series) > 1L) {
    
    for (i in seq.int(
      2L,
      length(return_series)
    )) {
      
      merged <-
        merge(
          merged,
          return_series[[i]],
          all = FALSE
        )
    }
  }
  
  # Restore readable pair names.
  colnames(merged) <-
    pair_names
  
  if (!is.null(fill_missing)) {
    merged[
      is.na(merged)
    ] <- fill_missing
  }
  
  merged
}

# -----------------------------------------------------------------------------
# Validate and normalise a fixed weight vector
# -----------------------------------------------------------------------------

normalise_portfolio_weights <- function(weights, asset_names) {
  if (is.null(names(weights))) {
    if (length(weights) !=
        length(asset_names)) {
      stop("Unnamed weights must match the number of return series.")
    }
    
    names(weights) <-
      asset_names
  }
  
  missing_assets <-
    setdiff(asset_names, names(weights))
  
  if (length(missing_assets) > 0L) {
    stop(paste0(
      "Weights are missing for: ",
      paste(missing_assets, collapse = ", ")
    ))
  }
  
  weights <-
    as.numeric(weights[asset_names])
  
  names(weights) <-
    asset_names
  
  if (any(!is.finite(weights))) {
    stop("Portfolio weights must all be finite.")
  }
  
  if (any(weights < 0)) {
    stop("Pair-sleeve portfolio weights must be non-negative.")
  }
  
  weight_sum <-
    sum(weights)
  
  if (!is.finite(weight_sum) ||
      weight_sum <= 0) {
    stop("Portfolio weights must sum to a positive value.")
  }
  
  weights /
    weight_sum
}


# -----------------------------------------------------------------------------
# Construct a fixed-weight portfolio
#
# Weighted daily pair-sleeve returns imply that capital is maintained at the
# specified target allocation across sleeves.
# -----------------------------------------------------------------------------

construct_pair_portfolio <- function(return_matrix,
                                     weights,
                                     portfolio_name,
                                     annualisation = 252) {
  asset_names <-
    colnames(return_matrix)
  
  weights <-
    normalise_portfolio_weights(weights = weights, asset_names = asset_names)
  
  return_values <-
    as.matrix(return_matrix)
  
  return_values[!is.finite(return_values)] <- 0
  
  portfolio_return <-
    drop(return_values %*%
           weights)
  
  portfolio_xts <-
    xts::xts(portfolio_return, order.by =
               zoo::index(return_matrix))
  
  colnames(portfolio_xts) <-
    portfolio_name
  
  performance <-
    performance_summary(returns = portfolio_xts, annualisation = annualisation)
  
  performance$Portfolio <-
    portfolio_name
  
  performance <-
    performance[, c("Portfolio", setdiff(names(performance), "Portfolio")), drop = FALSE]
  
  weight_table <-
    data.frame(
      Pair = asset_names,
      Weight = as.numeric(weights),
      stringsAsFactors = FALSE
    )
  
  list(
    name = portfolio_name,
    returns = portfolio_xts,
    weights = weight_table,
    performance = performance
  )
}


# -----------------------------------------------------------------------------
# Equal weighting
# -----------------------------------------------------------------------------

create_equal_pair_weights <- function(pair_names) {
  weights <-
    rep(1 / length(pair_names), length(pair_names))
  
  names(weights) <-
    pair_names
  
  weights
}


# -----------------------------------------------------------------------------
# Estimate ex-ante pair risk from formation-period prices
#
# The estimate uses the daily return of the formation-period hedged pair:
#
#   r_y - beta * r_x
#   ----------------
#      1 + |beta|
#
# No validation or test-period returns enter these risk estimates.
# -----------------------------------------------------------------------------

estimate_formation_pair_risk <- function(price_matrix,
                                         selected_pairs,
                                         periods,
                                         annualisation = 252,
                                         volatility_floor = 0.01) {
  formation <-
    periods[periods$Period ==
              "Formation", , drop = FALSE]
  
  risk_rows <-
    vector(mode = "list", length = nrow(selected_pairs))
  
  for (i in seq_len(nrow(selected_pairs))) {
    symbol_y <-
      selected_pairs$symbol_y[i]
    
    symbol_x <-
      selected_pairs$symbol_x[i]
    
    pair_name <-
      paste(symbol_y, symbol_x, sep = " / ")
    
    pair_prices <-
      extract_pair_prices(
        price_matrix = price_matrix,
        symbol_y = symbol_y,
        symbol_x = symbol_x,
        start_date = formation$Start,
        end_date = formation$End
      )
    
    model <-
      estimate_frozen_pair_model(pair_prices)
    
    log_y <-
      log(as.numeric(pair_prices[, 1]))
    
    log_x <-
      log(as.numeric(pair_prices[, 2]))
    
    pair_return <-
      (diff(log_y) -
         model$beta *
         diff(log_x)) /
      (1 +
         abs(model$beta))
    
    annualised_volatility <-
      stats::sd(pair_return, na.rm = TRUE) *
      sqrt(annualisation)
    
    effective_volatility <-
      max(annualised_volatility, volatility_floor)
    
    risk_rows[[i]] <-
      data.frame(
        Pair = pair_name,
        SymbolY = symbol_y,
        SymbolX = symbol_x,
        FormationBeta = model$beta,
        FormationAnnualisedVolatility =
          annualised_volatility,
        EffectiveVolatility =
          effective_volatility,
        stringsAsFactors = FALSE
      )
  }
  
  risk_table <-
    do.call(rbind, risk_rows)
  
  rownames(risk_table) <- NULL
  
  risk_table
}


# -----------------------------------------------------------------------------
# Inverse-volatility weights using formation information only
# -----------------------------------------------------------------------------

create_inverse_volatility_weights <- function(formation_risk_table) {
  inverse_volatility <-
    1 /
    formation_risk_table$EffectiveVolatility
  
  weights <-
    inverse_volatility /
    sum(inverse_volatility)
  
  names(weights) <-
    formation_risk_table$Pair
  
  weights
}


# -----------------------------------------------------------------------------
# Pair return correlation matrix
# -----------------------------------------------------------------------------

calculate_pair_return_correlations <- function(return_matrix) {
  stats::cor(as.matrix(return_matrix), use = "pairwise.complete.obs")
}


# -----------------------------------------------------------------------------
# Build both precommitted validation portfolios
# -----------------------------------------------------------------------------

build_validation_pair_portfolios <- function(validation_results,
                                             price_matrix,
                                             selected_pairs,
                                             periods,
                                             annualisation = 252) {
  net_returns <-
    collect_pair_returns(
      pair_results =
        validation_results$pair_results,
      return_column =
        "net_return",
      fill_missing =
        0
    )
  
  equal_weights <-
    create_equal_pair_weights(colnames(net_returns))
  
  equal_weight_portfolio <-
    construct_pair_portfolio(
      return_matrix =
        net_returns,
      weights =
        equal_weights,
      portfolio_name =
        "Equal Weight",
      annualisation =
        annualisation
    )
  
  formation_risk <-
    estimate_formation_pair_risk(
      price_matrix =
        price_matrix,
      selected_pairs =
        selected_pairs,
      periods =
        periods,
      annualisation =
        annualisation
    )
  
  inverse_volatility_weights <-
    create_inverse_volatility_weights(formation_risk)
  
  inverse_volatility_portfolio <-
    construct_pair_portfolio(
      return_matrix =
        net_returns,
      weights =
        inverse_volatility_weights,
      portfolio_name =
        "Formation Inverse Volatility",
      annualisation =
        annualisation
    )
  
  performance_comparison <-
    rbind(equal_weight_portfolio$performance,
          inverse_volatility_portfolio$performance)
  
  rownames(performance_comparison) <- NULL
  
  list(
    pair_returns = net_returns,
    pair_correlations =
      calculate_pair_return_correlations(net_returns),
    formation_risk = formation_risk,
    equal_weight =
      equal_weight_portfolio,
    inverse_volatility =
      inverse_volatility_portfolio,
    performance =
      performance_comparison
  )
}
