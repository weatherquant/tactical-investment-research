# =============================================================================
# RESEARCH UNIVERSE
# Adaptive Statistical Arbitrage
#
# Purpose:
#   Define an ex-ante, economically grouped universe of liquid US-listed
#   securities for relative-value research.
#
# Important:
#   Group membership is a research design choice, not a claim that every
#   security pair is cointegrated or suitable for live trading.
# =============================================================================


# -----------------------------------------------------------------------------
# Define the starter universe
#
# Keep the initial universe deliberately manageable. We first establish that
# the pair-selection and validation process works correctly before expanding
# the number of securities.
# -----------------------------------------------------------------------------

define_stat_arb_universe <- function() {
  universe <- data.frame(
    symbol = c(
      # Integrated energy
      "XOM",
      "CVX",
      
      # US money-centre banks
      "JPM",
      "BAC",
      "C",
      "WFC",
      
      # Payments
      "V",
      "MA",
      
      # Large-cap software
      "MSFT",
      "ORCL",
      
      # Semiconductors
      "NVDA",
      "AMD",
      "INTC",
      "QCOM",
      
      # Consumer staples
      "KO",
      "PEP",
      "PG",
      "CL",
      
      # US communications
      "T",
      "VZ",
      
      # Home improvement retail
      "HD",
      "LOW",
      
      # US rail transport
      "UNP",
      "CSX",
      "NSC",
      
      # Aerospace and defence
      "RTX",
      "LMT",
      "NOC"
    ),
    
    economic_group = c(
      rep("Integrated Energy", 2),
      
      rep("US Money-Centre Banks", 4),
      
      rep("Payments", 2),
      
      rep("Large-Cap Software", 2),
      
      rep("Semiconductors", 4),
      
      rep("Consumer Staples", 4),
      
      rep("US Communications", 2),
      
      rep("Home Improvement Retail", 2),
      
      rep("US Rail Transport", 3),
      
      rep("Aerospace and Defence", 3)
    ),
    
    stringsAsFactors = FALSE
  )
  
  validate_stat_arb_universe(universe)
  
  universe
}


# -----------------------------------------------------------------------------
# Validate the universe definition
# -----------------------------------------------------------------------------

validate_stat_arb_universe <- function(universe) {
  required_columns <- c("symbol", "economic_group")
  
  missing_columns <- setdiff(required_columns, names(universe))
  
  if (length(missing_columns) > 0L) {
    stop(paste0(
      "The universe is missing required columns: ",
      paste(missing_columns, collapse = ", ")
    ))
  }
  
  if (nrow(universe) < 2L) {
    stop("The research universe must contain at least two securities.")
  }
  
  if (anyNA(universe$symbol) ||
      anyNA(universe$economic_group)) {
    stop("The research universe contains missing symbols or groups.")
  }
  
  if (any(!nzchar(universe$symbol)) ||
      any(!nzchar(universe$economic_group))) {
    stop("The research universe contains blank symbols or groups.")
  }
  
  duplicated_symbols <-
    unique(universe$symbol[duplicated(universe$symbol)])
  
  if (length(duplicated_symbols) > 0L) {
    stop(paste0(
      "Duplicate symbols found in the universe: ",
      paste(duplicated_symbols, collapse = ", ")
    ))
  }
  
  group_sizes <-
    table(universe$economic_group)
  
  groups_with_one_security <-
    names(group_sizes[group_sizes < 2L])
  
  if (length(groups_with_one_security) > 0L) {
    warning(
      paste0(
        "The following groups contain fewer than two securities ",
        "and cannot generate candidate pairs: ",
        paste(groups_with_one_security, collapse = ", ")
      )
    )
  }
  
  invisible(TRUE)
}


# -----------------------------------------------------------------------------
# Create economically permissible pairs
#
# Only pairs within the same economic group are generated. This prevents a
# brute-force search across unrelated securities.
# -----------------------------------------------------------------------------

generate_candidate_pairs <- function(universe) {
  validate_stat_arb_universe(universe)
  
  group_names <-
    unique(universe$economic_group)
  
  pair_list <- list()
  
  pair_counter <- 1L
  
  for (group_name in group_names) {
    symbols <-
      universe$symbol[universe$economic_group ==
                        group_name]
    
    symbols <-
      sort(unique(symbols))
    
    if (length(symbols) < 2L) {
      next
    }
    
    combinations <-
      utils::combn(symbols, m = 2L, simplify = FALSE)
    
    for (pair in combinations) {
      pair_list[[pair_counter]] <-
        data.frame(
          pair_id =
            paste(pair[1], pair[2], sep = "__"),
          
          economic_group =
            group_name,
          
          symbol_y =
            pair[1],
          
          symbol_x =
            pair[2],
          
          stringsAsFactors =
            FALSE
        )
      
      pair_counter <-
        pair_counter + 1L
    }
  }
  
  if (length(pair_list) == 0L) {
    stop("No candidate pairs could be generated from the universe.")
  }
  
  candidate_pairs <-
    do.call(rbind, pair_list)
  
  rownames(candidate_pairs) <- NULL
  
  candidate_pairs
}


# -----------------------------------------------------------------------------
# Universe summary for reporting
# -----------------------------------------------------------------------------

summarise_stat_arb_universe <- function(universe) {
  validate_stat_arb_universe(universe)
  
  group_summary <-
    aggregate(symbol ~ economic_group, data =
                universe, FUN =
                length)
  
  names(group_summary)[names(group_summary) == "symbol"] <- "number_of_securities"
  
  group_summary <-
    group_summary[order(group_summary$economic_group), , drop = FALSE]
  
  rownames(group_summary) <- NULL
  
  group_summary
}


# -----------------------------------------------------------------------------
# Extract a simple symbol vector
# -----------------------------------------------------------------------------

get_universe_symbols <- function(universe) {
  validate_stat_arb_universe(universe)
  
  sort(unique(universe$symbol))
}