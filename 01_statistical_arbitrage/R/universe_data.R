# =============================================================================
# UNIVERSE DATA
# Adaptive Statistical Arbitrage
#
# Purpose:
#   Retrieve, validate and align adjusted daily prices for the complete
#   statistical-arbitrage research universe.
#
# Design principles:
#   - download each security independently;
#   - do not allow one failed ticker to abort the entire universe;
#   - preserve missing values across securities;
#   - only require complete overlap when an individual pair is analysed;
#   - generate an explicit data-availability report;
#   - optionally save the downloaded research snapshot.
# =============================================================================


# -----------------------------------------------------------------------------
# Download one security safely
# -----------------------------------------------------------------------------

download_single_symbol <- function(symbol, from, to, source = "yahoo") {
  symbol <-
    as.character(symbol)
  
  from <-
    as.Date(from)
  
  to <-
    as.Date(to)
  
  if (!nzchar(symbol)) {
    return(
      list(
        success =
          FALSE,
        
        symbol =
          symbol,
        
        prices =
          NULL,
        
        observations =
          0L,
        
        first_date =
          as.Date(NA),
        
        last_date =
          as.Date(NA),
        
        message =
          "Blank ticker symbol."
      )
    )
  }
  
  result <-
    tryCatch({
      market_data <-
        suppressWarnings(
          quantmod::getSymbols(
            Symbols =
              symbol,
            
            src =
              source,
            
            from =
              from,
            
            to =
              to,
            
            auto.assign =
              FALSE,
            
            warnings =
              FALSE
          )
        )
      
      # -----------------------------------------------------------------------
      # Extract adjusted close
      # -----------------------------------------------------------------------
      
      adjusted <-
        quantmod::Ad(market_data)
      
      adjusted <-
        adjusted[is.finite(as.numeric(adjusted)), ]
      
      if (NROW(adjusted) == 0L) {
        stop("Downloaded object contains no valid adjusted prices.")
      }
      
      colnames(adjusted) <-
        symbol
      
      list(
        success =
          TRUE,
        
        symbol =
          symbol,
        
        prices =
          adjusted,
        
        observations =
          NROW(adjusted),
        
        first_date =
          as.Date(zoo::index(adjusted)[1]),
        
        last_date =
          as.Date(zoo::index(adjusted)[NROW(adjusted)]),
        
        message =
          NA_character_
      )
      
    }, error = function(error) {
      list(
        success =
          FALSE,
        
        symbol =
          symbol,
        
        prices =
          NULL,
        
        observations =
          0L,
        
        first_date =
          as.Date(NA),
        
        last_date =
          as.Date(NA),
        
        message =
          conditionMessage(error)
      )
    })
  
  result
}


# -----------------------------------------------------------------------------
# Download complete universe
# -----------------------------------------------------------------------------

download_universe_prices <- function(universe,
                                     from,
                                     to,
                                     source = "yahoo",
                                     verbose = TRUE) {
  validate_stat_arb_universe(universe)
  
  symbols <-
    get_universe_symbols(universe)
  
  download_results <-
    vector(mode = "list", length = length(symbols))
  
  names(download_results) <-
    symbols
  
  for (i in seq_along(symbols)) {
    symbol <-
      symbols[i]
    
    if (verbose) {
      message(sprintf("Downloading %d/%d: %s", i, length(symbols), symbol))
    }
    
    download_results[[i]] <-
      download_single_symbol(
        symbol =
          symbol,
        
        from =
          from,
        
        to =
          to,
        
        source =
          source
      )
  }
  
  # ---------------------------------------------------------------------------
  # Availability report
  # ---------------------------------------------------------------------------
  
  availability_report <-
    do.call(rbind, lapply(download_results, function(result) {
      data.frame(
        Symbol =
          result$symbol,
        
        DownloadSuccess =
          result$success,
        
        Observations =
          result$observations,
        
        FirstDate =
          result$first_date,
        
        LastDate =
          result$last_date,
        
        DownloadMessage =
          result$message,
        
        stringsAsFactors =
          FALSE
      )
    }))
  
  rownames(availability_report) <- NULL
  
  # ---------------------------------------------------------------------------
  # Keep successful downloads only
  # ---------------------------------------------------------------------------
  
  successful_results <-
    download_results[vapply(download_results, function(result) {
      isTRUE(result$success)
    }, logical(1))]
  
  if (length(successful_results) == 0L) {
    stop("No securities were downloaded successfully.")
  }
  
  # ---------------------------------------------------------------------------
  # Outer merge
  #
  # all = TRUE is deliberate.
  #
  # We do NOT want the master universe to lose an observation merely because
  # one security was unavailable on that date.
  #
  # Pair-level complete cases are handled later by extract_pair_prices().
  # ---------------------------------------------------------------------------
  
  price_list <-
    lapply(successful_results, function(result) {
      result$prices
    })
  
  price_matrix <-
    Reduce(function(x, y) {
      merge(x, y, all = TRUE)
    }, price_list)
  
  # Ensure columns use ticker symbols rather than provider-generated names.
  
  colnames(price_matrix) <-
    names(successful_results)
  
  # ---------------------------------------------------------------------------
  # Return complete result
  # ---------------------------------------------------------------------------
  
  list(
    prices =
      price_matrix,
    
    availability =
      availability_report,
    
    successful_symbols =
      names(successful_results),
    
    failed_symbols =
      availability_report$Symbol[!availability_report$DownloadSuccess],
    
    raw_downloads =
      download_results
  )
}


# -----------------------------------------------------------------------------
# Add formation / validation / test observation counts
# -----------------------------------------------------------------------------

add_period_availability <- function(availability_report,
                                    price_matrix,
                                    periods) {
  report <-
    availability_report
  
  required_periods <-
    c("Formation", "Validation", "Test")
  
  missing_periods <-
    setdiff(required_periods, periods$Period)
  
  if (length(missing_periods) > 0L) {
    stop(paste0(
      "Missing research periods: ",
      paste(missing_periods, collapse = ", ")
    ))
  }
  
  count_valid_observations <- function(symbol, start_date, end_date) {
    if (!symbol %in%
        colnames(price_matrix)) {
      return(0L)
    }
    
    dates <-
      zoo::index(price_matrix)
    
    keep <-
      dates >=
      as.Date(start_date) &
      dates <=
      as.Date(end_date)
    
    series <-
      price_matrix[keep, symbol]
    
    sum(is.finite(as.numeric(series)))
  }
  
  for (period_name in required_periods) {
    period_definition <-
      periods[periods$Period ==
                period_name, , drop = FALSE]
    
    column_name <-
      paste0(period_name, "Observations")
    
    report[[column_name]] <-
      vapply(report$Symbol, function(symbol) {
        count_valid_observations(
          symbol =
            symbol,
          
          start_date =
            period_definition$Start,
          
          end_date =
            period_definition$End
        )
      }, integer(1))
  }
  
  report
}


# -----------------------------------------------------------------------------
# Pair-level overlap report
#
# This tells us whether each economically permissible candidate pair actually
# has enough common observations during the formation period.
# -----------------------------------------------------------------------------

create_pair_availability_report <- function(price_matrix,
                                            candidate_pairs,
                                            formation_start,
                                            formation_end,
                                            minimum_observations = 756L) {
  results <-
    vector(mode = "list", length =
             nrow(candidate_pairs))
  
  all_dates <-
    zoo::index(price_matrix)
  
  period_keep <-
    all_dates >=
    as.Date(formation_start) &
    all_dates <=
    as.Date(formation_end)
  
  formation_prices <-
    price_matrix[period_keep, ]
  
  for (i in seq_len(nrow(candidate_pairs))) {
    symbol_y <-
      candidate_pairs$symbol_y[i]
    
    symbol_x <-
      candidate_pairs$symbol_x[i]
    
    symbols_present <-
      c(symbol_y, symbol_x) %in%
      colnames(formation_prices)
    
    if (!all(symbols_present)) {
      missing_symbols <-
        c(symbol_y, symbol_x)[!symbols_present]
      
      results[[i]] <-
        data.frame(
          pair_id =
            candidate_pairs$pair_id[i],
          
          economic_group =
            candidate_pairs$economic_group[i],
          
          symbol_y =
            symbol_y,
          
          symbol_x =
            symbol_x,
          
          FormationOverlap =
            0L,
          
          MinimumRequired =
            minimum_observations,
          
          SufficientFormationData =
            FALSE,
          
          AvailabilityMessage =
            paste0(
              "Missing downloaded symbol(s): ",
              paste(missing_symbols, collapse = ", ")
            ),
          
          stringsAsFactors =
            FALSE
        )
      
      next
    }
    
    pair_matrix <-
      formation_prices[, c(symbol_y, symbol_x)]
    
    complete_rows <-
      stats::complete.cases(pair_matrix)
    
    finite_rows <-
      apply(as.matrix(pair_matrix), 1, function(x) {
        all(is.finite(x))
      })
    
    valid_rows <-
      complete_rows &
      finite_rows
    
    overlap <-
      sum(valid_rows)
    
    results[[i]] <-
      data.frame(
        pair_id =
          candidate_pairs$pair_id[i],
        
        economic_group =
          candidate_pairs$economic_group[i],
        
        symbol_y =
          symbol_y,
        
        symbol_x =
          symbol_x,
        
        FormationOverlap =
          overlap,
        
        MinimumRequired =
          minimum_observations,
        
        SufficientFormationData =
          overlap >=
          minimum_observations,
        
        AvailabilityMessage =
          if (overlap >=
              minimum_observations) {
            NA_character_
          } else {
            paste0("Only ", overlap, " overlapping formation observations.")
          },
        
        stringsAsFactors =
          FALSE
      )
  }
  
  report <-
    do.call(rbind, results)
  
  rownames(report) <- NULL
  
  report
}


# -----------------------------------------------------------------------------
# Save universe data snapshot
#
# The CSV snapshot is intentionally explicit and easy to inspect.
# RDS preserves the xts object for subsequent R analysis.
# -----------------------------------------------------------------------------

save_universe_snapshot <- function(universe_data, output_directory) {
  dir.create(output_directory,
             recursive = TRUE,
             showWarnings = FALSE)
  
  prices <-
    universe_data$prices
  
  price_export <-
    data.frame(Date =
                 as.Date(zoo::index(prices)),
               
               as.data.frame(prices),
               
               check.names =
                 FALSE)
  
  utils::write.csv(
    price_export,
    
    file =
      file.path(output_directory, "universe_adjusted_prices.csv"),
    
    row.names =
      FALSE
  )
  
  utils::write.csv(
    universe_data$availability,
    
    file =
      file.path(output_directory, "universe_data_availability.csv"),
    
    row.names =
      FALSE
  )
  
  saveRDS(prices,
          
          file =
            file.path(output_directory, "universe_adjusted_prices.rds"))
  
  invisible(TRUE)
}