read_csv_safe <- function(url, expected_columns = NULL) {
  temporary_file <-
    tempfile(fileext = ".txt")
  
  on.exit(unlink(temporary_file), add = TRUE)
  
  download_result <-
    suppressWarnings(tryCatch({
      utils::download.file(
        url = url,
        destfile = temporary_file,
        mode = "wb",
        quiet = TRUE
      )
      
      TRUE
    }, error = function(e) {
      e
    }))
  
  if (inherits(download_result, "error")) {
    stop("Download failed: ", conditionMessage(download_result))
  }
  
  lines <-
    readLines(temporary_file, warn = FALSE, encoding = "UTF-8")
  
  if (length(lines) == 0L) {
    stop("The data source returned an empty response.")
  }
  
  first_line <-
    trimws(lines[1])
  
  html_response <-
    grepl(
      pattern =
        "<!DOCTYPE|<html|<head|<body",
      x =
        paste(head(lines, 10L), collapse = " "),
      ignore.case = TRUE
    )
  
  if (html_response) {
    stop(
      "The data source returned an HTML page rather than CSV data. ",
      "This can occur when the provider rate-limits a request or rejects it."
    )
  }
  
  if (!grepl(pattern = ",",
             x = first_line,
             fixed = TRUE)) {
    stop(
      "The response does not appear to contain comma-separated data. ",
      "First line: ",
      substr(first_line, 1L, 120L)
    )
  }
  
  column_counts <-
    utils::count.fields(textConnection(lines), sep = ",", quote = "\"")
  
  expected_count <-
    column_counts[1]
  
  inconsistent_rows <-
    which(column_counts !=
            expected_count)
  
  if (length(inconsistent_rows) > 0L) {
    stop(
      "The downloaded response has inconsistent CSV field counts. ",
      "Header fields: ",
      expected_count,
      "; first inconsistent row: ",
      inconsistent_rows[1],
      "; row fields: ",
      column_counts[inconsistent_rows[1]],
      "."
    )
  }
  
  data <-
    tryCatch(
      utils::read.csv(
        file =
          temporary_file,
        stringsAsFactors =
          FALSE,
        check.names =
          FALSE,
        na.strings =
          c("", ".", "NA")
      ),
      error = function(e) {
        e
      }
    )
  
  if (inherits(data, "error")) {
    stop("CSV parsing failed: ", conditionMessage(data))
  }
  
  if (nrow(data) == 0L) {
    stop("The downloaded CSV contains no observations.")
  }
  
  if (!is.null(expected_columns)) {
    missing_columns <-
      setdiff(expected_columns, names(data))
    
    if (length(missing_columns) > 0L) {
      stop(
        "The downloaded data is missing required columns: ",
        paste(missing_columns, collapse = ", "),
        ". Returned columns: ",
        paste(names(data), collapse = ", ")
      )
    }
  }
  
  data
}

fetch_yahoo_etf <- function(symbol, start_date, end_date) {
  if (!requireNamespace("yfhist", quietly = TRUE)) {
    stop("Package 'yfhist' is required. ",
         "Install it using install.packages('yfhist').")
  }
  
  downloaded <-
    tryCatch(
      yfhist::get_data(
        symbols =
          symbol,
        from_date =
          format(as.Date(start_date), "%Y-%m-%d"),
        to_date =
          format(as.Date(end_date), "%Y-%m-%d"),
        interval =
          "1d"
      ),
      error = function(e) {
        e
      }
    )
  
  if (inherits(downloaded, "error")) {
    stop("Yahoo download failed for ",
         symbol,
         ": ",
         conditionMessage(downloaded))
  }
  
  if (is.list(downloaded) &&
      !is.data.frame(downloaded)) {
    if (symbol %in%
        names(downloaded)) {
      downloaded <-
        downloaded[[symbol]]
      
    } else if (length(downloaded) ==
               1L) {
      downloaded <-
        downloaded[[1L]]
      
    } else {
      stop("Yahoo returned an unexpected list structure for ",
           symbol,
           ".")
    }
  }
  
  data <-
    as.data.frame(downloaded, stringsAsFactors =
                    FALSE)
  
  names(data) <-
    tolower(names(data))
  
  date_column <-
    intersect(c("date", "index", "datetime", "timestamp"), names(data))
  
  if (length(date_column) ==
      0L) {
    stop(
      "Yahoo data for ",
      symbol,
      " does not contain a recognised date column. ",
      "Returned columns: ",
      paste(names(data), collapse = ", ")
    )
  }
  
  date_column <-
    date_column[1]
  
  required_columns <-
    c("open", "high", "low", "close", "volume")
  
  missing_columns <-
    setdiff(required_columns, names(data))
  
  if (length(missing_columns) >
      0L) {
    stop(
      "Yahoo data for ",
      symbol,
      " is missing: ",
      paste(missing_columns, collapse = ", "),
      ". Returned columns: ",
      paste(names(data), collapse = ", ")
    )
  }
  
  adjusted_column <-
    intersect(c("adjclose", "adjusted", "adjusted_close"), names(data))
  
  output <-
    data.frame(
      Date =
        as.Date(data[[date_column]]),
      Symbol =
        symbol,
      Open =
        as.numeric(data$open),
      High =
        as.numeric(data$high),
      Low =
        as.numeric(data$low),
      Close =
        as.numeric(data$close),
      Adjusted =
        if (length(adjusted_column) >
            0L) {
          as.numeric(data[[adjusted_column[1]]])
          
        } else {
          as.numeric(data$close)
        },
      Volume =
        as.numeric(data$volume),
      Source =
        "Yahoo Finance via yfhist",
      stringsAsFactors =
        FALSE
    )
  
  output <-
    output[!is.na(output$Date) &
             is.finite(output$Close) &
             output$Close >
             0, ]
  
  if (nrow(output) ==
      0L) {
    stop("Yahoo returned no usable observations for ", symbol, ".")
  }
  
  output[order(output$Date), ]
}

fetch_fred_series <- function(series_id, start_date, end_date, name = series_id) {
  u <- paste0(
    "https://fred.stlouisfed.org/graph/fredgraph.csv?id=",
    series_id,
    "&cosd=",
    start_date,
    "&coed=",
    end_date
  )
  x <-
    read_csv_safe(url = u,
                  expected_columns =
                    c("observation_date", series_id))
  names(x)[1:2] <- c("Date", name)
  x$Date <- as.Date(x$Date)
  x[[name]] <- suppressWarnings(as.numeric(x[[name]]))
  x
}

build_rates_credit_data <- function(config = rates_credit_config) {
  invisible(lapply(
    config$paths,
    dir.create,
    recursive = TRUE,
    showWarnings = FALSE
  ))
  
  # ---------------------------------------------------------------------------
  # ETF prices
  # ---------------------------------------------------------------------------
  
  etf_records <- list()
  
  for (symbol in names(config$stooq_symbols)) {
    message("Downloading ETF: ", symbol)
    
    etf_records[[symbol]] <-
      fetch_yahoo_etf(
        symbol = symbol,
        start_date = config$start_date,
        end_date = config$end_date
      )
  }
  
  etf <-
    do.call(rbind, etf_records)
  
  # ---------------------------------------------------------------------------
  # Treasury curve
  # ---------------------------------------------------------------------------
  
  treasury_records <- list()
  
  for (series_id in names(config$treasury_series)) {
    message("Downloading Treasury series: ", series_id)
    
    treasury_records[[series_id]] <-
      fetch_fred_series(
        series_id = series_id,
        start_date = config$start_date,
        end_date = config$end_date,
        name = series_id
      )
  }
  
  treasury <-
    Reduce(function(a, b) {
      merge(a, b, by = "Date", all = TRUE)
    }, treasury_records)
  
  # ---------------------------------------------------------------------------
  # Credit spreads
  # ---------------------------------------------------------------------------
  
  credit_records <- list()
  
  for (series_name in names(config$credit_series)) {
    series_id <-
      config$credit_series[[series_name]]
    
    message("Downloading credit series: ",
            series_name,
            " (",
            series_id,
            ")")
    
    credit_records[[series_name]] <-
      fetch_fred_series(
        series_id = series_id,
        start_date = config$start_date,
        end_date = config$end_date,
        name = series_name
      )
  }
  
  credit <-
    Reduce(function(a, b) {
      merge(a, b, by = "Date", all = TRUE)
    }, credit_records)
  
  # ---------------------------------------------------------------------------
  # Save processed data
  # ---------------------------------------------------------------------------
  
  saveRDS(etf, file.path(config$paths$processed, "etf_prices.rds"))
  
  saveRDS(treasury,
          file.path(config$paths$processed, "treasury_curve.rds"))
  
  saveRDS(credit,
          file.path(config$paths$processed, "credit_spreads.rds"))
  
  # ---------------------------------------------------------------------------
  # Return
  # ---------------------------------------------------------------------------
  
  list(etf = etf,
       treasury = treasury,
       credit = credit)
}