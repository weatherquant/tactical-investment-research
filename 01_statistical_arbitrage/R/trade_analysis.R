# =============================================================================
# TRADE ANALYSIS
# Adaptive Statistical Arbitrage
#
# Purpose:
#   Convert pair-level backtests into explicit trade ledgers and diagnostics.
#
# Assumed convention:
#   - position[t] is the position held during trading day t;
#   - the position was determined from information available at t - 1;
#   - return[t] is earned by position[t];
#   - transaction costs are charged when position changes.
# =============================================================================


# -----------------------------------------------------------------------------
# Classify an exit using the signal that generated the flat position
# -----------------------------------------------------------------------------

classify_trade_exit <- function(z_signal,
                                holding_days,
                                exit_z = 0.5,
                                stop_z = 4,
                                max_holding_days = 40L,
                                reached_end = FALSE) {
  
  if (isTRUE(reached_end)) {
    return("End of sample")
  }
  
  if (!is.finite(z_signal)) {
    return("Missing signal")
  }
  
  if (abs(z_signal) <= exit_z) {
    return("Equilibrium exit")
  }
  
  if (abs(z_signal) >= stop_z) {
    return("Statistical stop")
  }
  
  if (holding_days >= max_holding_days) {
    return("Time stop")
  }
  
  "Other"
}


# -----------------------------------------------------------------------------
# Construct a trade ledger from one backtest
# -----------------------------------------------------------------------------

build_trade_ledger <- function(backtest,
                               pair_name = NA_character_,
                               exit_z = 0.5,
                               stop_z = 4,
                               max_holding_days = 40L) {
  
  required_columns <-
    c(
      "z",
      "position",
      "gross_return",
      "transaction_cost",
      "net_return"
    )
  
  missing_columns <-
    setdiff(
      required_columns,
      colnames(backtest)
    )
  
  if (length(missing_columns) > 0L) {
    
    stop(
      paste0(
        "Backtest is missing required columns: ",
        paste(
          missing_columns,
          collapse = ", "
        )
      )
    )
  }
  
  dates <-
    as.Date(
      zoo::index(backtest)
    )
  
  z <-
    as.numeric(
      backtest[, "z"]
    )
  
  position <-
    as.numeric(
      backtest[, "position"]
    )
  
  gross_return <-
    as.numeric(
      backtest[, "gross_return"]
    )
  
  transaction_cost <-
    as.numeric(
      backtest[, "transaction_cost"]
    )
  
  net_return <-
    as.numeric(
      backtest[, "net_return"]
    )
  
  position[is.na(position)] <- 0
  gross_return[is.na(gross_return)] <- 0
  transaction_cost[is.na(transaction_cost)] <- 0
  net_return[is.na(net_return)] <- 0
  
  active <-
    position != 0
  
  entry_rows <-
    which(
      active &
        c(
          TRUE,
          !head(active, -1L)
        )
    )
  
  if (length(entry_rows) == 0L) {
    
    return(
      data.frame(
        Pair = character(),
        TradeNumber = integer(),
        Direction = character(),
        EntryDate = as.Date(character()),
        ExitDate = as.Date(character()),
        HoldingDays = integer(),
        EntryZ = numeric(),
        ExitSignalZ = numeric(),
        ExitReason = character(),
        GrossReturn = numeric(),
        TransactionCost = numeric(),
        NetReturn = numeric(),
        WinningTrade = logical(),
        stringsAsFactors = FALSE
      )
    )
  }
  
  trades <-
    vector(
      mode = "list",
      length = length(entry_rows)
    )
  
  for (j in seq_along(entry_rows)) {
    
    entry_row <-
      entry_rows[j]
    
    direction <-
      position[entry_row]
    
    later_rows <-
      seq.int(
        from = entry_row + 1L,
        to = length(position)
      )
    
    exit_candidates <-
      later_rows[
        position[later_rows] == 0
      ]
    
    reached_end <-
      length(exit_candidates) == 0L
    
    if (reached_end) {
      
      final_active_row <-
        length(position)
      
      exit_row <-
        length(position)
      
      return_rows <-
        entry_row:final_active_row
      
      cost_rows <-
        return_rows
      
      exit_signal_z <-
        z[final_active_row]
      
    } else {
      
      exit_row <-
        exit_candidates[1]
      
      final_active_row <-
        exit_row - 1L
      
      return_rows <-
        entry_row:final_active_row
      
      # Include the exit transaction cost charged on the first flat row.
      cost_rows <-
        entry_row:exit_row
      
      exit_signal_z <-
        if (exit_row > 1L) {
          z[exit_row - 1L]
        } else {
          NA_real_
        }
    }
    
    holding_days <-
      length(return_rows)
    
    gross_trade_return <-
      prod(
        1 + gross_return[return_rows],
        na.rm = TRUE
      ) - 1
    
    total_cost <-
      sum(
        transaction_cost[cost_rows],
        na.rm = TRUE
      )
    
    # Reconstruct net trade return using gross daily returns and explicit costs.
    net_trade_return <-
      prod(
        1 +
          gross_return[cost_rows] -
          transaction_cost[cost_rows],
        na.rm = TRUE
      ) - 1
    
    exit_reason <-
      classify_trade_exit(
        z_signal = exit_signal_z,
        holding_days = holding_days,
        exit_z = exit_z,
        stop_z = stop_z,
        max_holding_days = max_holding_days,
        reached_end = reached_end
      )
    
    trades[[j]] <-
      data.frame(
        
        Pair =
          pair_name,
        
        TradeNumber =
          j,
        
        Direction =
          if (direction > 0) {
            "Long spread"
          } else {
            "Short spread"
          },
        
        EntryDate =
          dates[entry_row],
        
        ExitDate =
          dates[exit_row],
        
        HoldingDays =
          holding_days,
        
        EntryZ =
          z[entry_row],
        
        ExitSignalZ =
          exit_signal_z,
        
        ExitReason =
          exit_reason,
        
        GrossReturn =
          gross_trade_return,
        
        TransactionCost =
          total_cost,
        
        NetReturn =
          net_trade_return,
        
        WinningTrade =
          net_trade_return > 0,
        
        stringsAsFactors =
          FALSE
      )
  }
  
  ledger <-
    do.call(
      rbind,
      trades
    )
  
  rownames(ledger) <- NULL
  
  ledger
}


# -----------------------------------------------------------------------------
# Summarise a trade ledger
# -----------------------------------------------------------------------------

summarise_trade_ledger <- function(trade_ledger,
                                   backtest = NULL,
                                   pair_name = NA_character_) {
  
  if (nrow(trade_ledger) == 0L) {
    
    return(
      data.frame(
        Pair = pair_name,
        NumberOfTrades = 0L,
        WinRate = NA_real_,
        AverageTradeReturn = NA_real_,
        MedianTradeReturn = NA_real_,
        AverageWinningTrade = NA_real_,
        AverageLosingTrade = NA_real_,
        ProfitFactor = NA_real_,
        AverageHoldingDays = NA_real_,
        MedianHoldingDays = NA_real_,
        MaximumHoldingDays = NA_integer_,
        GrossTradeReturnSum = 0,
        TransactionCostSum = 0,
        NetTradeReturnSum = 0,
        TimeInMarket = if (is.null(backtest)) NA_real_ else 0,
        ActiveDayHitRate = NA_real_,
        stringsAsFactors = FALSE
      )
    )
  }
  
  winners <-
    trade_ledger$NetReturn[
      trade_ledger$NetReturn > 0
    ]
  
  losers <-
    trade_ledger$NetReturn[
      trade_ledger$NetReturn < 0
    ]
  
  gross_profit <-
    sum(
      winners,
      na.rm = TRUE
    )
  
  gross_loss <-
    abs(
      sum(
        losers,
        na.rm = TRUE
      )
    )
  
  profit_factor <-
    if (gross_loss > 0) {
      gross_profit / gross_loss
    } else if (gross_profit > 0) {
      Inf
    } else {
      NA_real_
    }
  
  time_in_market <-
    NA_real_
  
  active_day_hit_rate <-
    NA_real_
  
  if (!is.null(backtest)) {
    
    position <-
      as.numeric(
        backtest[, "position"]
      )
    
    net_return <-
      as.numeric(
        backtest[, "net_return"]
      )
    
    active_days <-
      is.finite(position) &
      position != 0
    
    time_in_market <-
      mean(
        active_days,
        na.rm = TRUE
      )
    
    if (any(active_days)) {
      
      active_day_hit_rate <-
        mean(
          net_return[active_days] > 0,
          na.rm = TRUE
        )
    }
  }
  
  data.frame(
    
    Pair =
      if (
        all(is.na(trade_ledger$Pair))
      ) {
        pair_name
      } else {
        trade_ledger$Pair[1]
      },
    
    NumberOfTrades =
      nrow(trade_ledger),
    
    WinRate =
      mean(
        trade_ledger$WinningTrade,
        na.rm = TRUE
      ),
    
    AverageTradeReturn =
      mean(
        trade_ledger$NetReturn,
        na.rm = TRUE
      ),
    
    MedianTradeReturn =
      stats::median(
        trade_ledger$NetReturn,
        na.rm = TRUE
      ),
    
    AverageWinningTrade =
      if (length(winners) > 0L) {
        mean(winners)
      } else {
        NA_real_
      },
    
    AverageLosingTrade =
      if (length(losers) > 0L) {
        mean(losers)
      } else {
        NA_real_
      },
    
    ProfitFactor =
      profit_factor,
    
    AverageHoldingDays =
      mean(
        trade_ledger$HoldingDays,
        na.rm = TRUE
      ),
    
    MedianHoldingDays =
      stats::median(
        trade_ledger$HoldingDays,
        na.rm = TRUE
      ),
    
    MaximumHoldingDays =
      max(
        trade_ledger$HoldingDays,
        na.rm = TRUE
      ),
    
    GrossTradeReturnSum =
      sum(
        trade_ledger$GrossReturn,
        na.rm = TRUE
      ),
    
    TransactionCostSum =
      sum(
        trade_ledger$TransactionCost,
        na.rm = TRUE
      ),
    
    NetTradeReturnSum =
      sum(
        trade_ledger$NetReturn,
        na.rm = TRUE
      ),
    
    TimeInMarket =
      time_in_market,
    
    ActiveDayHitRate =
      active_day_hit_rate,
    
    stringsAsFactors =
      FALSE
  )
}


# -----------------------------------------------------------------------------
# Analyse all pair backtests produced by the validation engine
# -----------------------------------------------------------------------------

analyse_pair_results <- function(pair_results,
                                 exit_z = 0.5,
                                 stop_z = 4,
                                 max_holding_days = 40L) {
  
  ledgers <-
    list()
  
  summaries <-
    list()
  
  counter <- 1L
  
  for (result in pair_results) {
    
    if (
      is.null(result$backtest) ||
      is.null(result$performance)
    ) {
      next
    }
    
    pair_name <-
      if (
        "Pair" %in%
        names(result$performance)
      ) {
        as.character(
          result$performance$Pair[1]
        )
      } else {
        paste0(
          "Pair ",
          counter
        )
      }
    
    ledger <-
      build_trade_ledger(
        backtest = result$backtest,
        pair_name = pair_name,
        exit_z = exit_z,
        stop_z = stop_z,
        max_holding_days = max_holding_days
      )
    
    summary <-
      summarise_trade_ledger(
        trade_ledger = ledger,
        backtest = result$backtest,
        pair_name = pair_name
      )
    
    ledgers[[pair_name]] <-
      ledger
    
    summaries[[counter]] <-
      summary
    
    counter <-
      counter + 1L
  }
  
  combined_ledger <-
    if (length(ledgers) > 0L) {
      do.call(
        rbind,
        ledgers
      )
    } else {
      data.frame()
    }
  
  combined_summary <-
    if (length(summaries) > 0L) {
      do.call(
        rbind,
        summaries
      )
    } else {
      data.frame()
    }
  
  rownames(combined_ledger) <- NULL
  rownames(combined_summary) <- NULL
  
  list(
    ledgers = ledgers,
    combined_ledger = combined_ledger,
    summary = combined_summary
  )
}