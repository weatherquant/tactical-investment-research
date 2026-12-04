# =============================================================================
# EMPIRICAL FUTURES-CURVE DATA
# Nasdaq Data Link CHRIS adapter with cache and explicit failure reporting.
# =============================================================================

url_encode <- function(x)
  utils::URLencode(x, reserved = TRUE)

nasdaq_dataset_url <- function(dataset_code,
                               start_date,
                               end_date,
                               api_key = "") {
  # Preserve the slash between the database and dataset codes.
  base <-
    paste0("https://data.nasdaq.com/api/v3/datasets/",
           dataset_code,
           ".csv")
  
  query <-
    c(paste0("start_date=", as.Date(start_date)),
      paste0("end_date=", as.Date(end_date)),
      "order=asc")
  
  if (nzchar(api_key)) {
    query <-
      c(query, paste0("api_key=", utils::URLencode(api_key, reserved = TRUE)))
  }
  
  paste0(base, "?", paste(query, collapse = "&"))
}

pick_price_column <- function(x) {
  candidates <- c("Settle", "Settlement", "Last", "Close", "Value")
  hit <- candidates[candidates %in% names(x)]
  if (!length(hit)) {
    numeric_cols <- names(x)[vapply(x, is.numeric, logical(1))]
    if (!length(numeric_cols))
      stop("No numeric price column found.")
    return(numeric_cols[1])
  }
  hit[1]
}

standardise_contract_data <- function(raw, symbol, contract_rank, dataset_code) {
  if (!"Date" %in% names(raw))
    stop("Downloaded dataset has no Date column.")
  price_col <- pick_price_column(raw)
  out <- data.frame(
    Date = as.Date(raw$Date),
    Symbol = symbol,
    Contract = as.integer(contract_rank),
    MonthsAhead = as.numeric(contract_rank),
    Settlement = as.numeric(raw[[price_col]]),
    Volume = if ("Volume" %in% names(raw))
      as.numeric(raw$Volume)
    else
      NA_real_,
    OpenInterest = if ("Open Interest" %in% names(raw))
      as.numeric(raw[["Open Interest"]])
    else
      NA_real_,
    Source = "empirical_nasdaq_datalink",
    DatasetCode = dataset_code,
    stringsAsFactors = FALSE
  )
  out <- out[is.finite(out$Settlement) &
               out$Settlement > 0 & !is.na(out$Date), ]
  out[order(out$Date), , drop = FALSE]
}

download_one_contract <- function(symbol,
                                  dataset_code,
                                  contract_rank,
                                  start_date,
                                  end_date,
                                  api_key = "",
                                  cache_file = NULL,
                                  overwrite = FALSE) {
  if (!is.null(cache_file) && file.exists(cache_file) && !overwrite) {
    return(readRDS(cache_file))
  }
  result <- tryCatch({
    raw <-
      suppressWarnings(
        utils::read.csv(
          nasdaq_dataset_url(dataset_code, start_date, end_date, api_key),
          stringsAsFactors = FALSE,
          check.names = FALSE
        )
      )
    data <- standardise_contract_data(raw, symbol, contract_rank, dataset_code)
    if (!nrow(data))
      stop("No valid positive settlement observations returned.")
    list(
      success = TRUE,
      data = data,
      message = NA_character_,
      dataset_code = dataset_code
    )
  }, error = function(e) {
    error_message <-
      conditionMessage(e)
    
    if (nzchar(api_key)) {
      error_message <-
        gsub(api_key, "[REDACTED]", error_message, fixed = TRUE)
    }
    
    list(
      success = FALSE,
      data = NULL,
      message = error_message,
      dataset_code = dataset_code
    )
  })
  
  if (!is.null(cache_file)) {
    dir.create(dirname(cache_file),
               recursive = TRUE,
               showWarnings = FALSE)
    saveRDS(result, cache_file)
  }
  result
}

download_empirical_curves <- function(universe, config, verbose = TRUE) {
  validate_commodity_universe(universe)
  api_key <- Sys.getenv(config$api_key_env, unset = "")
  records <- list()
  report <- list()
  k <- 1L
  r <- 1L
  for (i in seq_len(nrow(universe))) {
    for (contract_rank in config$contracts) {
      code <- paste0(universe$nasdaq_prefix[i], contract_rank)
      cache_file <- file.path(config$paths$raw,
                              paste0(universe$symbol[i], "_", contract_rank, ".rds"))
      if (verbose)
        message("Empirical request: ", code)
      ans <- download_one_contract(
        symbol = universe$symbol[i],
        dataset_code = code,
        contract_rank = contract_rank,
        start_date = config$start_date,
        end_date = config$end_date,
        api_key = api_key,
        cache_file = if (config$cache_downloads)
          cache_file
        else
          NULL,
        overwrite = config$overwrite_cache
      )
      report[[r]] <- data.frame(
        Symbol = universe$symbol[i],
        Contract = contract_rank,
        DatasetCode = code,
        Success = ans$success,
        Observations = if (ans$success)
          nrow(ans$data)
        else
          0L,
        FirstDate = if (ans$success)
          min(ans$data$Date)
        else
          as.Date(NA),
        LastDate = if (ans$success)
          max(ans$data$Date)
        else
          as.Date(NA),
        Message = ans$message,
        stringsAsFactors = FALSE
      )
      r <- r + 1L
      if (ans$success) {
        records[[k]] <- ans$data
        k <- k + 1L
      }
    }
  }
  list(
    data = if (length(records))
      do.call(rbind, records)
    else
      NULL,
    report = do.call(rbind, report),
    api_key_present = nzchar(api_key)
  )
}
