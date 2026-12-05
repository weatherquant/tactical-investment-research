# Contract-level VIX futures downloader.
# Public Cboe sources:
#   2013 archive: CFE_<monthcode><yy>_VX.csv
#   later contract files: VX_YYYY-MM-DD.csv

vx_month_codes <- c(
  `1` = "F",
  `2` = "G",
  `3` = "H",
  `4` = "J",
  `5` = "K",
  `6` = "M",
  `7` = "N",
  `8` = "Q",
  `9` = "U",
  `10` = "V",
  `11` = "X",
  `12` = "Z"
)

third_wednesday <- function(year, month) {
  d <- seq(as.Date(sprintf("%04d-%02d-01", year, month)), as.Date(
    if (month == 12)
      sprintf("%04d-01-01", year + 1)
    else
      sprintf("%04d-%02d-01", year, month + 1)
  ) - 1, by = "day")
  wed <- d[as.POSIXlt(d)$wday == 3]
  wed[3]
}

vx_contract_calendar <- function(start_date, end_date, extra_months = 8L) {
  s <- as.POSIXlt(as.Date(start_date))
  e <- as.POSIXlt(as.Date(end_date))
  ym0 <- as.Date(sprintf("%04d-%02d-01", s$year + 1900, s$mon + 1))
  ym1 <- as.Date(sprintf("%04d-%02d-01", e$year + 1900, e$mon + 1))
  months <- seq(ym0, seq(ym1, by = "month", length.out = extra_months +
                           1L)[extra_months + 1L], by = "month")
  data.frame(
    Year = as.integer(format(months, "%Y")),
    Month = as.integer(format(months, "%m")),
    stringsAsFactors = FALSE
  )
}

vx_contract_url_candidates <- function(year, month) {
  expiry <- third_wednesday(year, month)
  code <- unname(vx_month_codes[as.character(month)])
  yy <- substr(as.character(year), 3, 4)
  modern <- paste0(
    "https://cdn.cboe.com/data/us/futures/market_statistics/historical_data/VX/VX_",
    expiry,
    ".csv"
  )
  archive <- paste0(
    "https://cdn.cboe.com/resources/futures/archive/volume-and-price/CFE_",
    code,
    yy,
    "_VX.csv"
  )
  unique(c(if (year >= 2014)
    modern
    else
      archive, archive, modern))
}

vx_contract_cache_file <- function(year, month, config)
  file.path(config$paths$raw,
            "vx_contracts",
            sprintf("VX_%04d_%02d.csv", year, month))

parse_vx_contract_file <- function(path, year, month) {
  x <- tryCatch(
    utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE),
    error = function(e)
      NULL
  )
  if (is.null(x) || !nrow(x))
    return(NULL)
  n <- names(x)
  trade_col <- intersect(c("Trade Date", "Trade.Date", "TradeDate"), n)[1]
  settle_col <- intersect(c(
    "Settle",
    "Settlement",
    "Settlement Price",
    "Settlement.Price"
  ),
  n)[1]
  vol_col <- intersect(c("Total Volume", "Total.Volume", "Volume"), n)[1]
  oi_col <- intersect(c("Open Interest", "Open.Interest"), n)[1]
  if (is.na(trade_col) || is.na(settle_col))
    return(NULL)
  td <- as.Date(x[[trade_col]], tryFormats = c("%Y-%m-%d", "%m/%d/%Y"))
  settle <- suppressWarnings(as.numeric(x[[settle_col]]))
  out <- data.frame(
    TradeDate = td,
    Product = "VX",
    ContractMonth = sprintf("%04d-%02d", year, month),
    Symbol = paste0("VX", vx_month_codes[as.character(month)], substr(as.character(year), 3, 4)),
    ExpirationDate = max(td, na.rm = TRUE),
    Settlement = settle,
    Volume = if (!is.na(vol_col))
      suppressWarnings(as.numeric(x[[vol_col]]))
    else
      NA_real_,
    OpenInterest = if (!is.na(oi_col))
      suppressWarnings(as.numeric(x[[oi_col]]))
    else
      NA_real_,
    stringsAsFactors = FALSE
  )
  out <- out[!is.na(out$TradeDate) &
               is.finite(out$Settlement) & out$Settlement > 0, ]
  if (!nrow(out))
    return(NULL)
  out
}

fetch_vx_contract <- function(year,
                              month,
                              config = volatility_config,
                              refresh = FALSE) {
  f <- vx_contract_cache_file(year, month, config)
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  if (file.exists(f) && !refresh)
    return(f)
  urls <- vx_contract_url_candidates(year, month)
  for (u in urls) {
    tmp <- tempfile(fileext = ".csv")
    ok <- tryCatch({
      utils::download.file(u, tmp, mode = "wb", quiet = TRUE)
      TRUE
    }, error = function(e)
      FALSE)
    if (ok) {
      parsed <- parse_vx_contract_file(tmp, year, month)
      if (!is.null(parsed) &&
          nrow(parsed)) {
        file.copy(tmp, f, overwrite = TRUE)
        unlink(tmp)
        return(f)
      }
    }
    if (file.exists(tmp))
      unlink(tmp)
  }
  message("No usable public Cboe contract file: ",
          year,
          "-",
          sprintf("%02d", month))
  NA_character_
}

update_vix_futures_cache <- function(config = volatility_config, refresh =
                                       FALSE) {
  cal <- vx_contract_calendar(config$start_date, config$end_date, extra_months =
                                8L)
  files <- character()
  for (i in seq_len(nrow(cal))) {
    message("VX contract ",
            i,
            "/",
            nrow(cal),
            ": ",
            cal$Year[i],
            "-",
            sprintf("%02d", cal$Month[i]))
    f <- fetch_vx_contract(cal$Year[i], cal$Month[i], config, refresh)
    if (!is.na(f))
      files <- c(files, f)
    Sys.sleep(config$request_pause_seconds)
  }
  invisible(files)
}

read_cached_vix_futures <- function(config = volatility_config) {
  dirp <- file.path(config$paths$raw, "vx_contracts")
  files <- list.files(dirp, pattern = "^VX_[0-9]{4}_[0-9]{2}\\.csv$", full.names =
                        TRUE)
  rows <- lapply(files, function(f) {
    m <- regmatches(basename(f),
                    regexec("VX_([0-9]{4})_([0-9]{2})\\.csv", basename(f)))[[1]]
    if (length(m) != 3)
      return(NULL)
    parse_vx_contract_file(f, as.integer(m[2]), as.integer(m[3]))
  })
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows))
    return(data.frame())
  out <- do.call(rbind, rows)
  out <- out[out$TradeDate >= config$start_date &
               out$TradeDate <= config$end_date &
               out$ExpirationDate >= out$TradeDate, ]
  out <- out[order(out$TradeDate, out$ExpirationDate), ]
  saveRDS(out,
          file.path(config$paths$processed, "vix_futures_settlements.rds"))
  out
}

make_daily_futures_curve <- function(futures, monthly_only = TRUE) {
  if (is.null(futures) ||
      nrow(futures) == 0L) {
    return(data.frame())
  }
  
  x <-
    futures
  
  x$TradeDate <-
    as.Date(x$TradeDate)
  
  x$ExpirationDate <-
    as.Date(x$ExpirationDate)
  
  x$Settlement <-
    suppressWarnings(as.numeric(x$Settlement))
  
  x <-
    x[!is.na(x$TradeDate) &
        !is.na(x$ExpirationDate) &
        is.finite(x$Settlement) &
        x$Settlement > 0 &
        x$ExpirationDate >= x$TradeDate, ]
  
  if (nrow(x) == 0L) {
    stop("No unexpired VX contract observations remain after validation.")
  }
  
  dates <-
    sort(unique(x$TradeDate))
  
  rows <-
    vector(mode = "list", length = length(dates))
  
  for (i in seq_along(dates)) {
    trade_date <-
      dates[i]
    
    z <-
      x[x$TradeDate == trade_date, ]
    
    z <-
      z[order(z$ExpirationDate), ]
    
    z <-
      z[!duplicated(z$ExpirationDate), ]
    
    number_of_contracts <-
      min(6L, nrow(z))
    
    if (number_of_contracts > 0L) {
      selection <-
        seq_len(number_of_contracts)
      
      rows[[i]] <-
        data.frame(
          Date =
            as.Date(trade_date, origin = "1970-01-01"),
          Contract =
            selection,
          Symbol =
            z$Symbol[selection],
          Expiration =
            as.Date(z$ExpirationDate[selection], origin = "1970-01-01"),
          Settlement =
            z$Settlement[selection],
          DTE =
            as.integer(z$ExpirationDate[selection] -
                         trade_date),
          Volume =
            z$Volume[selection],
          OpenInterest =
            z$OpenInterest[selection],
          stringsAsFactors =
            FALSE
        )
    }
  }
  
  rows <-
    Filter(Negate(is.null), rows)
  
  if (length(rows) == 0L) {
    stop("No daily VX curves could be assembled.")
  }
  
  output <-
    do.call(rbind, rows)
  
  rownames(output) <-
    NULL
  
  output
}

validate_vx_curve <- function(curve) {
  if (!nrow(curve))
    return(data.frame())
  f1 <- curve[curve$Contract == 1, ]
  f2 <- curve[curve$Contract == 2, ]
  data.frame(
    Metric = c(
      "Front DTE median",
      "Front DTE max",
      "Front observations",
      "Second observations"
    ),
    Value = c(
      median(f1$DTE, na.rm = TRUE),
      max(f1$DTE, na.rm = TRUE),
      nrow(f1),
      nrow(f2)
    )
  )
}
