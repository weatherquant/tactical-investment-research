# =============================================================================
# WALK-FORWARD VALIDATION
# Adaptive Statistical Arbitrage
#
# Purpose:
#   Evaluate selected statistical-arbitrage pairs on data that follows the
#   formation period.
#
# Research principle:
#   Information used to estimate the relationship must precede the period
#   over which strategy performance is evaluated.
# =============================================================================


# -----------------------------------------------------------------------------
# Create chronological research periods
# -----------------------------------------------------------------------------

define_research_periods <- function(formation_start  = "2010-01-01",
                                    formation_end    = "2018-12-31",
                                    validation_start = "2019-01-01",
                                    validation_end   = "2021-12-31",
                                    test_start       = "2022-01-01",
                                    test_end         = NULL) {
  # If no final test date is supplied, use today's date.
  if (is.null(test_end)) {
    test_end <- as.character(Sys.Date())
  }
  
  # Convert each date explicitly.
  formation_start <-
    as.Date(formation_start)
  
  formation_end <-
    as.Date(formation_end)
  
  validation_start <-
    as.Date(validation_start)
  
  validation_end <-
    as.Date(validation_end)
  
  test_start <-
    as.Date(test_start)
  
  test_end <-
    as.Date(test_end)
  
  # Check that all dates converted successfully.
  research_dates <-
    c(
      formation_start,
      formation_end,
      validation_start,
      validation_end,
      test_start,
      test_end
    )
  
  if (anyNA(research_dates)) {
    stop("One or more research-period dates could not be converted to Date.")
  }
  
  periods <-
    data.frame(
      Period =
        c("Formation", "Validation", "Test"),
      
      Start =
        c(formation_start, validation_start, test_start),
      
      End =
        c(formation_end, validation_end, test_end),
      
      stringsAsFactors =
        FALSE
    )
  
  # ---------------------------------------------------------------------------
  # Validate each individual period
  # ---------------------------------------------------------------------------
  
  if (any(periods$Start > periods$End)) {
    stop("At least one research period starts after it ends.")
  }
  
  # ---------------------------------------------------------------------------
  # Validate chronological ordering
  # ---------------------------------------------------------------------------
  
  if (formation_end >= validation_start) {
    stop("Formation and validation periods overlap.")
  }
  
  if (validation_end >= test_start) {
    stop("Validation and test periods overlap.")
  }
  
  periods
}

# -----------------------------------------------------------------------------
# Slice an xts price object by date
# -----------------------------------------------------------------------------

slice_price_period <- function(prices, start_date, end_date) {
  dates <-
    zoo::index(prices)
  
  keep <-
    dates >=
    as.Date(start_date) &
    dates <=
    as.Date(end_date)
  
  result <-
    prices[keep, ]
  
  result <-
    stats::na.omit(result)
  
  result
}


# -----------------------------------------------------------------------------
# Estimate a static formation-period relationship
#
# This version deliberately freezes alpha and beta estimated from prior data.
# It provides a clean out-of-sample benchmark.
# -----------------------------------------------------------------------------

estimate_frozen_pair_model <- function(training_prices) {
  if (NCOL(training_prices) != 2L) {
    stop("estimate_frozen_pair_model() requires exactly two price series.")
  }
  
  y <-
    log(as.numeric(training_prices[, 1]))
  
  x <-
    log(as.numeric(training_prices[, 2]))
  
  fit <-
    stats::lm(y ~ x)
  
  alpha <-
    unname(stats::coef(fit)[1])
  
  beta <-
    unname(stats::coef(fit)[2])
  
  training_spread <-
    y -
    alpha -
    beta * x
  
  spread_mean <-
    mean(training_spread, na.rm = TRUE)
  
  spread_sd <-
    stats::sd(training_spread, na.rm = TRUE)
  
  if (!is.finite(spread_sd) ||
      spread_sd <= 0) {
    stop("Training spread has invalid standard deviation.")
  }
  
  list(
    alpha =
      alpha,
    
    beta =
      beta,
    
    spread_mean =
      spread_mean,
    
    spread_sd =
      spread_sd,
    
    fitted_model =
      fit
  )
}


# -----------------------------------------------------------------------------
# Backtest a genuinely frozen model on the next period
#
# The model parameters and signal standardisation are estimated from TRAINING
# data only.
# -----------------------------------------------------------------------------

backtest_frozen_pair <- function(test_prices,
                                 frozen_model,
                                 entry_z = 2,
                                 exit_z = 0.5,
                                 stop_z = 4,
                                 max_holding_days = 40L,
                                 one_way_cost_bps = 5) {
  if (NCOL(test_prices) != 2L) {
    stop("backtest_frozen_pair() requires exactly two price series.")
  }
  
  y <-
    log(as.numeric(test_prices[, 1]))
  
  x <-
    log(as.numeric(test_prices[, 2]))
  
  alpha <-
    frozen_model$alpha
  
  beta <-
    frozen_model$beta
  
  spread <-
    y -
    alpha -
    beta * x
  
  # ---------------------------------------------------------------------------
  # IMPORTANT:
  #
  # Standardisation parameters come from the previous training window.
  # Test-period observations therefore do not determine their own z-score
  # mean or standard deviation.
  # ---------------------------------------------------------------------------
  
  z <-
    (spread -
       frozen_model$spread_mean) /
    frozen_model$spread_sd
  
  position <-
    generate_positions(
      z =
        z,
      
      entry_z =
        entry_z,
      
      exit_z =
        exit_z,
      
      stop_z =
        stop_z,
      
      max_holding_days =
        max_holding_days
    )
  
  return_y <-
    c(NA_real_, diff(y))
  
  return_x <-
    c(NA_real_, diff(x))
  
  gross_return <-
    position *
    (return_y -
       beta * return_x) /
    (1 +
       abs(beta))
  
  costs <-
    apply_transaction_costs(
      gross_return =
        gross_return,
      
      position =
        position,
      
      one_way_cost_bps =
        one_way_cost_bps
    )
  
  xts::xts(
    cbind(
      price_y =
        as.numeric(test_prices[, 1]),
      
      price_x =
        as.numeric(test_prices[, 2]),
      
      spread =
        spread,
      
      z =
        z,
      
      position =
        position,
      
      gross_return =
        costs$gross_return,
      
      turnover =
        costs$turnover,
      
      transaction_cost =
        costs$transaction_cost,
      
      net_return =
        costs$net_return
    ),
    
    order.by =
      zoo::index(test_prices)
  )
}


# -----------------------------------------------------------------------------
# Evaluate one selected pair
#
# Formation -> Validation
#
# Formation estimates are frozen and evaluated on validation.
# -----------------------------------------------------------------------------

evaluate_pair_validation <- function(price_matrix,
                                     symbol_y,
                                     symbol_x,
                                     periods,
                                     entry_z = 2,
                                     exit_z = 0.5,
                                     stop_z = 4,
                                     max_holding_days = 40L,
                                     one_way_cost_bps = 5,
                                     annualisation = 252) {
  formation <-
    periods[periods$Period ==
              "Formation", , drop = FALSE]
  
  validation <-
    periods[periods$Period ==
              "Validation", , drop = FALSE]
  
  pair_prices <-
    extract_pair_prices(price_matrix =
                          price_matrix,
                        
                        symbol_y =
                          symbol_y,
                        
                        symbol_x =
                          symbol_x)
  
  formation_prices <-
    slice_price_period(
      prices =
        pair_prices,
      
      start_date =
        formation$Start,
      
      end_date =
        formation$End
    )
  
  validation_prices <-
    slice_price_period(
      prices =
        pair_prices,
      
      start_date =
        validation$Start,
      
      end_date =
        validation$End
    )
  
  if (NROW(formation_prices) < 252L) {
    stop(paste0(symbol_y, "/", symbol_x, ": insufficient formation data."))
  }
  
  if (NROW(validation_prices) < 50L) {
    stop(paste0(symbol_y, "/", symbol_x, ": insufficient validation data."))
  }
  
  model <-
    estimate_frozen_pair_model(formation_prices)
  
  backtest <-
    backtest_frozen_pair(
      test_prices =
        validation_prices,
      
      frozen_model =
        model,
      
      entry_z =
        entry_z,
      
      exit_z =
        exit_z,
      
      stop_z =
        stop_z,
      
      max_holding_days =
        max_holding_days,
      
      one_way_cost_bps =
        one_way_cost_bps
    )
  
  performance <-
    performance_summary(returns =
                          backtest[, "net_return"], annualisation =
                          annualisation)
  
  performance$Pair <-
    paste(symbol_y, symbol_x, sep = " / ")
  
  performance$SymbolY <-
    symbol_y
  
  performance$SymbolX <-
    symbol_x
  
  performance$EvaluationPeriod <-
    "Validation"
  
  performance$TrainingStart <-
    formation$Start
  
  performance$TrainingEnd <-
    formation$End
  
  performance$EvaluationStart <-
    validation$Start
  
  performance$EvaluationEnd <-
    validation$End
  
  performance$EstimatedAlpha <-
    model$alpha
  
  performance$EstimatedBeta <-
    model$beta
  
  performance$AverageDailyTurnover <-
    mean(backtest[, "turnover"], na.rm = TRUE)
  
  list(model =
         model,
       
       backtest =
         backtest,
       
       performance =
         performance)
}


# -----------------------------------------------------------------------------
# Validation evaluation for all selected pairs
# -----------------------------------------------------------------------------

evaluate_selected_pairs_validation <- function(price_matrix,
                                               selected_pairs,
                                               periods,
                                               entry_z = 2,
                                               exit_z = 0.5,
                                               stop_z = 4,
                                               max_holding_days = 40L,
                                               one_way_cost_bps = 5,
                                               annualisation = 252) {
  if (nrow(selected_pairs) == 0L) {
    stop("No selected pairs supplied for validation.")
  }
  
  results <-
    vector(mode = "list", length =
             nrow(selected_pairs))
  
  for (i in seq_len(nrow(selected_pairs))) {
    symbol_y <-
      selected_pairs$symbol_y[i]
    
    symbol_x <-
      selected_pairs$symbol_x[i]
    
    message(sprintf(
      "Validating pair %d/%d: %s / %s",
      i,
      nrow(selected_pairs),
      symbol_y,
      symbol_x
    ))
    
    results[[i]] <-
      tryCatch(
        evaluate_pair_validation(
          price_matrix =
            price_matrix,
          
          symbol_y =
            symbol_y,
          
          symbol_x =
            symbol_x,
          
          periods =
            periods,
          
          entry_z =
            entry_z,
          
          exit_z =
            exit_z,
          
          stop_z =
            stop_z,
          
          max_holding_days =
            max_holding_days,
          
          one_way_cost_bps =
            one_way_cost_bps,
          
          annualisation =
            annualisation
        ),
        
        error =
          function(error) {
            list(
              model =
                NULL,
              
              backtest =
                NULL,
              
              performance =
                data.frame(
                  Pair =
                    paste(symbol_y, symbol_x, sep = " / "),
                  
                  SymbolY =
                    symbol_y,
                  
                  SymbolX =
                    symbol_x,
                  
                  EvaluationPeriod =
                    "Validation",
                  
                  Error =
                    conditionMessage(error),
                  
                  stringsAsFactors =
                    FALSE
                )
            )
          }
      )
  }
  
  performance_columns <-
    unique(unlist(lapply(results, function(x) {
      names(x$performance)
    })))
  
  align_performance_columns <-
    function(x) {
      performance <-
        x$performance
      
      missing_columns <-
        setdiff(performance_columns, names(performance))
      
      for (column_name in
           missing_columns) {
        performance[[column_name]] <-
          NA
      }
      
      performance[, performance_columns, drop = FALSE]
    }
  
  performance_table <-
    do.call(rbind, lapply(results, align_performance_columns))
  
  rownames(performance_table) <- NULL
  
  list(pair_results =
         results, performance =
         performance_table)
}


# -----------------------------------------------------------------------------
# Validation -> Final test
#
# IMPORTANT:
#   This function should only be run after the research specification and pair
#   selection rules have been frozen.
#
# Training information for the final test consists of formation + validation.
# The final test period itself is not used for estimation.
# -----------------------------------------------------------------------------

evaluate_pair_final_test <- function(price_matrix,
                                     symbol_y,
                                     symbol_x,
                                     periods,
                                     entry_z = 2,
                                     exit_z = 0.5,
                                     stop_z = 4,
                                     max_holding_days = 40L,
                                     one_way_cost_bps = 5,
                                     annualisation = 252) {
  formation <-
    periods[periods$Period ==
              "Formation", , drop = FALSE]
  
  validation <-
    periods[periods$Period ==
              "Validation", , drop = FALSE]
  
  test_period <-
    periods[periods$Period ==
              "Test", , drop = FALSE]
  
  pair_prices <-
    extract_pair_prices(price_matrix =
                          price_matrix,
                        
                        symbol_y =
                          symbol_y,
                        
                        symbol_x =
                          symbol_x)
  
  # ---------------------------------------------------------------------------
  # Re-estimation dataset:
  # formation + validation only.
  # ---------------------------------------------------------------------------
  
  training_prices <-
    slice_price_period(
      prices =
        pair_prices,
      
      start_date =
        formation$Start,
      
      end_date =
        validation$End
    )
  
  final_test_prices <-
    slice_price_period(
      prices =
        pair_prices,
      
      start_date =
        test_period$Start,
      
      end_date =
        test_period$End
    )
  
  if (NROW(training_prices) < 252L) {
    stop(paste0(
      symbol_y,
      "/",
      symbol_x,
      ": insufficient pre-test training data."
    ))
  }
  
  if (NROW(final_test_prices) < 50L) {
    stop(paste0(symbol_y, "/", symbol_x, ": insufficient final-test data."))
  }
  
  frozen_model <-
    estimate_frozen_pair_model(training_prices)
  
  backtest <-
    backtest_frozen_pair(
      test_prices =
        final_test_prices,
      
      frozen_model =
        frozen_model,
      
      entry_z =
        entry_z,
      
      exit_z =
        exit_z,
      
      stop_z =
        stop_z,
      
      max_holding_days =
        max_holding_days,
      
      one_way_cost_bps =
        one_way_cost_bps
    )
  
  performance <-
    performance_summary(returns =
                          backtest[, "net_return"], annualisation =
                          annualisation)
  
  performance$Pair <-
    paste(symbol_y, symbol_x, sep = " / ")
  
  performance$SymbolY <-
    symbol_y
  
  performance$SymbolX <-
    symbol_x
  
  performance$EvaluationPeriod <-
    "Final Test"
  
  performance$TrainingStart <-
    formation$Start
  
  performance$TrainingEnd <-
    validation$End
  
  performance$EvaluationStart <-
    test_period$Start
  
  performance$EvaluationEnd <-
    test_period$End
  
  performance$EstimatedAlpha <-
    frozen_model$alpha
  
  performance$EstimatedBeta <-
    frozen_model$beta
  
  performance$AverageDailyTurnover <-
    mean(backtest[, "turnover"], na.rm = TRUE)
  
  list(model =
         frozen_model,
       
       backtest =
         backtest,
       
       performance =
         performance)
}