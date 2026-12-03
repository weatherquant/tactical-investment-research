# =============================================================================
# PAIR SCREENING
# Adaptive Statistical Arbitrage
#
# Purpose:
#   Evaluate economically permissible candidate pairs during a formation period
#   without using subsequent trading returns.
#
# Screening dimensions:
#   - data availability
#   - return correlation
#   - OLS cointegrating regression
#   - residual ADF statistic
#   - Phillips-Ouliaris cointegration statistic
#   - mean-reversion half-life
#   - residual volatility
#   - hedge-ratio stability
#   - non-directional selection score
# =============================================================================


# -----------------------------------------------------------------------------
# Safely extract one adjusted-price pair
# -----------------------------------------------------------------------------

extract_pair_prices <- function(price_matrix,
                                symbol_y,
                                symbol_x,
                                start_date = NULL,
                                end_date = NULL) {
  required_symbols <-
    c(symbol_y, symbol_x)
  
  missing_symbols <-
    setdiff(required_symbols, colnames(price_matrix))
  
  if (length(missing_symbols) > 0L) {
    stop(paste0(
      "Price matrix is missing: ",
      paste(missing_symbols, collapse = ", ")
    ))
  }
  
  pair_prices <-
    price_matrix[, required_symbols]
  
  if (!is.null(start_date) ||
      !is.null(end_date)) {
    available_dates <-
      zoo::index(pair_prices)
    
    keep <-
      rep(TRUE, length(available_dates))
    
    if (!is.null(start_date)) {
      keep <-
        keep &
        available_dates >=
        as.Date(start_date)
    }
    
    if (!is.null(end_date)) {
      keep <-
        keep &
        available_dates <=
        as.Date(end_date)
    }
    
    pair_prices <-
      pair_prices[keep, ]
  }
  
  pair_prices <-
    stats::na.omit(pair_prices)
  
  if (NROW(pair_prices) == 0L) {
    stop(paste0(
      "No overlapping observations for ",
      symbol_y,
      " and ",
      symbol_x,
      "."
    ))
  }
  
  pair_prices
}


# -----------------------------------------------------------------------------
# Price and return correlation
#
# Price correlation is included descriptively. Return correlation is the
# primary correlation diagnostic because correlation between non-stationary
# price levels can be misleading.
# -----------------------------------------------------------------------------

calculate_pair_correlations <- function(pair_prices) {
  if (NCOL(pair_prices) != 2L) {
    stop("calculate_pair_correlations() requires two price series.")
  }
  
  log_prices <-
    log(as.matrix(pair_prices))
  
  log_returns <-
    diff(log_prices)
  
  price_correlation <-
    stats::cor(log_prices[, 1], log_prices[, 2], use = "complete.obs")
  
  return_correlation <-
    stats::cor(log_returns[, 1], log_returns[, 2], use = "complete.obs")
  
  data.frame(
    PriceCorrelation =
      unname(price_correlation),
    
    ReturnCorrelation =
      unname(return_correlation)
  )
}


# -----------------------------------------------------------------------------
# OLS cointegrating regression
# -----------------------------------------------------------------------------

estimate_cointegrating_regression <- function(pair_prices) {
  if (NCOL(pair_prices) != 2L) {
    stop("estimate_cointegrating_regression() requires two price series.")
  }
  
  y <-
    log(as.numeric(pair_prices[, 1]))
  
  x <-
    log(as.numeric(pair_prices[, 2]))
  
  fit <-
    stats::lm(y ~ x)
  
  alpha <-
    unname(stats::coef(fit)[1])
  
  beta <-
    unname(stats::coef(fit)[2])
  
  residuals <-
    as.numeric(stats::residuals(fit))
  
  residual_standard_deviation <-
    stats::sd(residuals, na.rm = TRUE)
  
  regression_summary <-
    data.frame(
      Alpha =
        alpha,
      
      Beta =
        beta,
      
      ResidualStandardDeviation =
        residual_standard_deviation
    )
  
  list(summary =
         regression_summary,
       
       residuals =
         residuals,
       
       fitted_model =
         fit)
}

# -----------------------------------------------------------------------------
# Residual ADF diagnostic
#
# The residual series is estimated from the formation-period cointegrating
# regression and then tested for a unit root.
# -----------------------------------------------------------------------------

residual_adf_diagnostic <- function(residuals, lags = 5L) {
  residuals <-
    as.numeric(stats::na.omit(residuals))
  
  if (length(residuals) < 50L) {
    stop("Insufficient observations for residual ADF testing.")
  }
  
  test <-
    urca::ur.df(residuals,
                
                type =
                  "none",
                
                lags =
                  lags,
                
                selectlags =
                  "AIC")
  
  data.frame(
    ResidualADFStatistic =
      unname(test@teststat[1]),
    
    ResidualADFCritical1Percent =
      unname(test@cval[1, "1pct"]),
    
    ResidualADFCritical5Percent =
      unname(test@cval[1, "5pct"]),
    
    ResidualADFCritical10Percent =
      unname(test@cval[1, "10pct"]),
    
    ResidualADFReject5Percent =
      unname(test@teststat[1]) <
      unname(test@cval[1, "5pct"])
  )
}


# -----------------------------------------------------------------------------
# Phillips-Ouliaris cointegration diagnostic
# -----------------------------------------------------------------------------

phillips_ouliaris_diagnostic <- function(pair_prices) {
  if (NCOL(pair_prices) != 2L) {
    stop("phillips_ouliaris_diagnostic() requires exactly two price series.")
  }
  
  log_prices <-
    log(as.matrix(pair_prices))
  
  test <-
    urca::ca.po(log_prices,
                
                demean =
                  "constant",
                
                type =
                  "Pu",
                
                lag =
                  "short")
  
  statistic <-
    as.numeric(test@teststat[1])
  
  critical_matrix <-
    test@cval
  
  # ---------------------------------------------------------------------------
  # urca stores Phillips-Ouliaris critical values as a matrix.
  #
  # Extract the first row because we are evaluating the statistic returned
  # for this two-series Pu test.
  # ---------------------------------------------------------------------------
  
  critical_values <-
    as.numeric(critical_matrix[1, ])
  
  if (length(critical_values) < 3L) {
    stop("Phillips-Ouliaris critical-value matrix has an unexpected structure.")
  }
  
  critical_1pct <-
    critical_values[1]
  
  critical_5pct <-
    critical_values[2]
  
  critical_10pct <-
    critical_values[3]
  
  # ---------------------------------------------------------------------------
  # For the Pu statistic, larger values provide evidence against the null
  # of no cointegration.
  # ---------------------------------------------------------------------------
  
  reject_5pct <-
    statistic >
    critical_5pct
  
  data.frame(
    POStatistic =
      statistic,
    
    POCritical1Percent =
      critical_1pct,
    
    POCritical5Percent =
      critical_5pct,
    
    POCritical10Percent =
      critical_10pct,
    
    POReject5Percent =
      reject_5pct
  )
}

# -----------------------------------------------------------------------------
# Phillips-Ouliaris Pz robustness diagnostic
#
# Pz is invariant to the normalisation of the cointegrating vector.
# We therefore use it as an additional robustness test alongside Pu.
# -----------------------------------------------------------------------------

phillips_ouliaris_pz_diagnostic <- function(pair_prices) {
  if (NCOL(pair_prices) != 2L) {
    stop("phillips_ouliaris_pz_diagnostic() requires exactly two price series.")
  }
  
  log_prices <-
    log(as.matrix(pair_prices))
  
  test <-
    urca::ca.po(log_prices,
                
                demean =
                  "constant",
                
                type =
                  "Pz",
                
                lag =
                  "short")
  
  statistic <-
    as.numeric(test@teststat[1])
  
  critical_matrix <-
    test@cval
  
  critical_values <-
    as.numeric(critical_matrix[1, ])
  
  if (length(critical_values) < 3L) {
    stop("Phillips-Ouliaris Pz critical-value matrix has an unexpected structure.")
  }
  
  critical_1pct <-
    critical_values[1]
  
  critical_5pct <-
    critical_values[2]
  
  critical_10pct <-
    critical_values[3]
  
  reject_5pct <-
    statistic >
    critical_5pct
  
  data.frame(
    PzStatistic =
      statistic,
    
    PzCritical1Percent =
      critical_1pct,
    
    PzCritical5Percent =
      critical_5pct,
    
    PzCritical10Percent =
      critical_10pct,
    
    PzReject5Percent =
      reject_5pct
  )
}

# -----------------------------------------------------------------------------
# Rolling hedge-ratio stability
#
# Lower coefficient of variation and lower range indicate a more stable hedge
# ratio. This is diagnostic information, not an automatic trading rule.
# -----------------------------------------------------------------------------

calculate_beta_stability <- function(pair_prices, window = 252L) {
  y <-
    log(as.numeric(pair_prices[, 1]))
  
  x <-
    log(as.numeric(pair_prices[, 2]))
  
  rolling_model <-
    rolling_ols(y =
                  y, x =
                  x, window =
                  window)
  
  valid_beta <-
    rolling_model$beta[is.finite(rolling_model$beta)]
  
  if (length(valid_beta) < 20L) {
    return(
      data.frame(
        BetaMean =
          NA_real_,
        
        BetaStandardDeviation =
          NA_real_,
        
        BetaCoefficientOfVariation =
          NA_real_,
        
        BetaRange =
          NA_real_
      )
    )
  }
  
  beta_mean <-
    mean(valid_beta)
  
  beta_sd <-
    stats::sd(valid_beta)
  
  beta_cv <-
    if (is.finite(beta_mean) &&
        abs(beta_mean) > .Machine$double.eps) {
      beta_sd /
        abs(beta_mean)
      
    } else {
      NA_real_
    }
  
  data.frame(
    BetaMean =
      beta_mean,
    
    BetaStandardDeviation =
      beta_sd,
    
    BetaCoefficientOfVariation =
      beta_cv,
    
    BetaRange =
      diff(range(valid_beta))
  )
}


# -----------------------------------------------------------------------------
# Screen a single pair
# -----------------------------------------------------------------------------

screen_single_pair <- function(price_matrix,
                               pair_definition,
                               formation_start,
                               formation_end,
                               minimum_observations = 756L,
                               adf_lags = 5L,
                               beta_window = 252L) {
  symbol_y <-
    pair_definition$symbol_y[1]
  
  symbol_x <-
    pair_definition$symbol_x[1]
  
  pair_id <-
    pair_definition$pair_id[1]
  
  economic_group <-
    pair_definition$economic_group[1]
  
  result_on_error <- function(message) {
    data.frame(
      pair_id =
        pair_id,
      
      economic_group =
        economic_group,
      
      symbol_y =
        symbol_y,
      
      symbol_x =
        symbol_x,
      
      FormationStart =
        as.Date(formation_start),
      
      FormationEnd =
        as.Date(formation_end),
      
      Observations =
        NA_integer_,
      
      ScreeningStatus =
        "ERROR",
      
      ScreeningMessage =
        as.character(message),
      
      stringsAsFactors =
        FALSE
    )
  }
  
  tryCatch({
    pair_prices <-
      extract_pair_prices(
        price_matrix =
          price_matrix,
        
        symbol_y =
          symbol_y,
        
        symbol_x =
          symbol_x,
        
        start_date =
          formation_start,
        
        end_date =
          formation_end
      )
    
    observations <-
      NROW(pair_prices)
    
    if (observations <
        minimum_observations) {
      result <-
        result_on_error(
          paste0(
            "Insufficient observations: ",
            observations,
            " available; ",
            minimum_observations,
            " required."
          )
        )
      
      result$Observations <-
        observations
      
      result$ScreeningStatus <-
        "INSUFFICIENT_DATA"
      
      return(result)
    }
    
    correlations <-
      calculate_pair_correlations(pair_prices)
    
    cointegrating_regression <-
      estimate_cointegrating_regression(pair_prices)
    
    adf <-
      residual_adf_diagnostic(residuals =
                                cointegrating_regression$residuals, lags =
                                adf_lags)
    
    po <-
      phillips_ouliaris_diagnostic(pair_prices)
    
    pz <-
      phillips_ouliaris_pz_diagnostic(pair_prices)
    
    half_life <-
      estimate_half_life(cointegrating_regression$residuals)
    
    beta_stability <-
      calculate_beta_stability(pair_prices =
                                 pair_prices, window =
                                 beta_window)
    
    data.frame(
      pair_id =
        pair_id,
      
      economic_group =
        economic_group,
      
      symbol_y =
        symbol_y,
      
      symbol_x =
        symbol_x,
      
      FormationStart =
        as.Date(formation_start),
      
      FormationEnd =
        as.Date(formation_end),
      
      Observations =
        observations,
      
      correlations,
      
      cointegrating_regression$summary,
      
      adf,
      
      po,
      
      pz,
      
      EstimatedHalfLifeDays =
        half_life,
      
      beta_stability,
      
      ScreeningStatus =
        "OK",
      
      ScreeningMessage =
        NA_character_,
      
      stringsAsFactors =
        FALSE
    )
    
  }, error = function(error) {
    result_on_error(conditionMessage(error))
  })
}


# -----------------------------------------------------------------------------
# Rank-based screening score
#
# This score deliberately excludes subsequent strategy returns.
#
# Better candidates receive:
#   - stronger return correlation;
#   - more negative residual ADF statistic;
#   - shorter but positive half-life;
#   - greater beta stability.
#
# The score is a transparent research-ranking device, not a probability of
# future profitability.
# -----------------------------------------------------------------------------

add_pair_screening_score <- function(screening_results, maximum_half_life = 126) {
  results <-
    screening_results
  
  results$EligibleForRanking <-
    results$ScreeningStatus == "OK" &
    is.finite(results$ReturnCorrelation) &
    is.finite(results$ResidualADFStatistic) &
    is.finite(results$EstimatedHalfLifeDays) &
    results$EstimatedHalfLifeDays > 0 &
    results$EstimatedHalfLifeDays <=
    maximum_half_life &
    is.finite(results$BetaCoefficientOfVariation)
  
  results$CorrelationRank <-
    NA_real_
  
  results$ADFRank <-
    NA_real_
  
  results$HalfLifeRank <-
    NA_real_
  
  results$BetaStabilityRank <-
    NA_real_
  
  eligible <-
    which(results$EligibleForRanking)
  
  if (length(eligible) > 0L) {
    n_eligible <-
      length(eligible)
    
    percentile_rank <- function(x, decreasing = FALSE) {
      if (length(x) == 1L) {
        return(1)
      }
      
      if (decreasing) {
        ranks <-
          rank(-x, ties.method = "average")
        
      } else {
        ranks <-
          rank(x, ties.method = "average")
      }
      
      1 -
        (ranks - 1) /
        (length(x) - 1)
    }
    
    # Higher absolute return correlation is better.
    
    results$CorrelationRank[eligible] <-
      percentile_rank(abs(results$ReturnCorrelation[eligible]), decreasing = TRUE)
    
    # More negative ADF statistic is better.
    
    results$ADFRank[eligible] <-
      percentile_rank(results$ResidualADFStatistic[eligible], decreasing = FALSE)
    
    # Shorter positive half-life is better.
    
    results$HalfLifeRank[eligible] <-
      percentile_rank(results$EstimatedHalfLifeDays[eligible], decreasing = FALSE)
    
    # Lower beta coefficient of variation is better.
    
    results$BetaStabilityRank[eligible] <-
      percentile_rank(results$BetaCoefficientOfVariation[eligible], decreasing = FALSE)
  }
  
  results$ScreeningScore <-
    with(
      results,
      
      0.25 *
        CorrelationRank +
        
        0.35 *
        ADFRank +
        
        0.20 *
        HalfLifeRank +
        
        0.20 *
        BetaStabilityRank
    )
  
  results$ScreeningRank <-
    NA_integer_
  
  ranked_rows <-
    which(is.finite(results$ScreeningScore))
  
  if (length(ranked_rows) > 0L) {
    results$ScreeningRank[ranked_rows] <-
      rank(-results$ScreeningScore[ranked_rows], ties.method = "min")
  }
  
  results <-
    results[order(
      is.na(results$ScreeningRank),
      results$ScreeningRank,
      results$economic_group,
      results$pair_id
    ), , drop = FALSE]
  
  rownames(results) <- NULL
  
  results
}


# -----------------------------------------------------------------------------
# Screen the complete candidate universe
# -----------------------------------------------------------------------------

screen_candidate_pairs <- function(price_matrix,
                                   candidate_pairs,
                                   formation_start,
                                   formation_end,
                                   minimum_observations = 756L,
                                   adf_lags = 5L,
                                   beta_window = 252L,
                                   maximum_half_life = 126) {
  required_pair_columns <-
    c("pair_id", "economic_group", "symbol_y", "symbol_x")
  
  missing_pair_columns <-
    setdiff(required_pair_columns, names(candidate_pairs))
  
  if (length(missing_pair_columns) > 0L) {
    stop(paste0(
      "candidate_pairs is missing: ",
      paste(missing_pair_columns, collapse = ", ")
    ))
  }
  
  if (as.Date(formation_start) >
      as.Date(formation_end)) {
    stop("formation_start must not be after formation_end.")
  }
  
  results <-
    vector(mode = "list", length = nrow(candidate_pairs))
  
  for (i in seq_len(nrow(candidate_pairs))) {
    message(sprintf(
      "Screening pair %d/%d: %s",
      i,
      nrow(candidate_pairs),
      candidate_pairs$pair_id[i]
    ))
    
    results[[i]] <-
      screen_single_pair(
        price_matrix =
          price_matrix,
        
        pair_definition =
          candidate_pairs[i, , drop = FALSE],
        
        formation_start =
          formation_start,
        
        formation_end =
          formation_end,
        
        minimum_observations =
          minimum_observations,
        
        adf_lags =
          adf_lags,
        
        beta_window =
          beta_window
      )
  }
  
  all_column_names <-
    unique(unlist(lapply(results, names)))
  
  align_columns <- function(result) {
    missing_columns <-
      setdiff(all_column_names, names(result))
    
    for (column_name in
         missing_columns) {
      result[[column_name]] <-
        NA
    }
    
    result[, all_column_names, drop = FALSE]
  }
  
  results <-
    lapply(results, align_columns)
  
  screening_results <-
    do.call(rbind, results)
  
  rownames(screening_results) <- NULL
  
  add_pair_screening_score(screening_results = screening_results,
                           
                           maximum_half_life =
                             maximum_half_life)
}


# -----------------------------------------------------------------------------
# Select candidates without reference to subsequent trading performance
# -----------------------------------------------------------------------------

select_screened_pairs <- function(screening_results,
                                  top_n = 10L,
                                  require_adf_rejection = TRUE,
                                  require_po_rejection = FALSE,
                                  minimum_return_correlation = 0.30,
                                  maximum_half_life = 126,
                                  maximum_beta_cv = 1.00,
                                  maximum_pairs_per_group = 2L) {
  eligible <-
    screening_results[screening_results$ScreeningStatus == "OK" &
                        screening_results$EligibleForRanking %in% TRUE &
                        abs(screening_results$ReturnCorrelation) >=
                        minimum_return_correlation &
                        screening_results$EstimatedHalfLifeDays >
                        0 &
                        screening_results$EstimatedHalfLifeDays <=
                        maximum_half_life &
                        screening_results$BetaCoefficientOfVariation <=
                        maximum_beta_cv, , drop = FALSE]
  
  if (require_adf_rejection) {
    eligible <-
      eligible[eligible$ResidualADFReject5Percent %in%
                 TRUE, , drop = FALSE]
  }
  
  if (require_po_rejection) {
    eligible <-
      eligible[eligible$POReject5Percent %in%
                 TRUE, , drop = FALSE]
  }
  
  eligible <-
    eligible[order(eligible$ScreeningRank), , drop = FALSE]
  
  if (nrow(eligible) == 0L) {
    return(eligible)
  }
  
  selected_rows <-
    integer()
  
  group_counts <-
    integer()
  
  names(group_counts) <-
    character()
  
  for (i in seq_len(nrow(eligible))) {
    group_name <-
      eligible$economic_group[i]
    
    current_count <-
      if (group_name %in%
          names(group_counts)) {
        group_counts[group_name]
        
      } else {
        0L
      }
    
    if (current_count >=
        maximum_pairs_per_group) {
      next
    }
    
    selected_rows <-
      c(selected_rows, i)
    
    group_counts[group_name] <-
      current_count + 1L
    
    if (length(selected_rows) >=
        top_n) {
      break
    }
  }
  
  selected <-
    eligible[selected_rows, , drop = FALSE]
  
  selected$SelectedOrder <-
    seq_len(nrow(selected))
  
  rownames(selected) <- NULL
  
  selected
}
