# Paper 5 common-return panel and frozen descriptive metrics.
# Uses already-downloaded observed Cboe benchmark levels and SPY adjusted prices.

panel_daily_return <- function(level)
  c(NA_real_, diff(log(level)))

panel_max_dd_duration <- function(r) {
  r <- r[is.finite(r)]
  if (!length(r))
    return(NA_integer_)
  w <- cumprod(exp(r))
  uw <- w / cummax(w) - 1
  run <- best <- 0L
  for (v in uw < 0) {
    if (isTRUE(v)) {
      run <- run + 1L
      best <- max(best, run)
    } else
      run <- 0L
  }
  best
}

panel_stats <- function(r, dates) {
  ok <- is.finite(r)
  r <- r[ok]
  dates <- dates[ok]
  n <- length(r)
  if (n < 2)
    return(data.frame())
  simple <- exp(r) - 1
  wealth <- cumprod(1 + simple)
  dd <- wealth / cummax(wealth) - 1
  s <- stats::sd(simple)
  downside <- sqrt(mean(pmin(simple, 0)^2)) * sqrt(252)
  q05 <- as.numeric(stats::quantile(simple, .05, names = FALSE, type = 7))
  es <- mean(simple[simple <= q05])
  skew <- if (s > 0)
    mean((simple - mean(simple))^3) / s^3
  else
    NA_real_
  exk <- if (s > 0)
    mean((simple - mean(simple))^4) / s^4 - 3
  else
    NA_real_
  mon <- tapply(simple, format(dates, "%Y-%m"), function(z)
    prod(1 + z) - 1)
  data.frame(
    Observations = n,
    CAGR = tail(wealth, 1)^(252 / n) - 1,
    AnnualisedVolatility = s * sqrt(252),
    Sharpe = if (s > 0)
      mean(simple) / s * sqrt(252)
    else
      NA_real_,
    Sortino = if (downside > 0)
      mean(simple) * 252 / downside
    else
      NA_real_,
    MaximumDrawdown = min(dd),
    DrawdownDurationDays = panel_max_dd_duration(r),
    Skewness = skew,
    ExcessKurtosis = exk,
    VaR95 = q05,
    ExpectedShortfall95 = es,
    WorstDay = min(simple),
    WorstMonth = min(mon, na.rm = TRUE),
    stringsAsFactors = FALSE
  )
}

build_common_return_panel <- function(option_feasibility,
                                      primary_start = as.Date("2008-08-26"),
                                      extended_start = as.Date("2007-01-03"),
                                      end_date = NULL,
                                      output_dir = "05_option_overlays/output/tables") {
  idx <- option_feasibility$cboe
  eq <- option_feasibility$equity
  if (!nrow(idx) ||
      !nrow(eq))
    stop("Option feasibility data are empty")
  if (is.null(end_date))
    end_date <- min(max(idx$Date), max(eq$Date))
  
  make_wide <- function(symbols, start) {
    pieces <- lapply(symbols, function(s) {
      z <- idx[idx$Symbol == s, c("Date", "Level")]
      names(z)[2] <- s
      z
    })
    e <- eq[, c("Date", "Level")]
    names(e)[2] <- "SPY"
    pieces <- c(list(e), pieces)
    x <- Reduce(function(a, b)
      merge(a, b, by = "Date", all = FALSE), pieces)
    x <- x[x$Date >= start & x$Date <= end_date, ]
    x[order(x$Date), ]
  }
  
  primary_symbols <- c("BXM", "PUT", "PPUT", "CLL", "CLLZ", "BXY", "BXMD")
  extended_symbols <- c("BXM", "PUT", "PPUT", "CLLZ", "BXY", "BXMD")
  primary_levels <- make_wide(primary_symbols, primary_start)
  extended_levels <- make_wide(extended_symbols, extended_start)
  
  to_returns <- function(levels) {
    out <- data.frame(Date = levels$Date)
    for (n in setdiff(names(levels), "Date"))
      out[[n]] <- panel_daily_return(levels[[n]])
    out
  }
  primary_returns <- to_returns(primary_levels)
  extended_returns <- to_returns(extended_levels)
  
  # The published CLL history contains an unexplained level discontinuity
  # on 16 October 2009. The raw source is preserved unchanged, but this
  # date is excluded from all strategies in the common-sample analysis.
  excluded_common_dates <-
    as.Date(c("2009-10-16", "2013-03-11", "2013-03-12"))
  
  primary_levels <-
    primary_levels[!primary_levels$Date %in%
                     excluded_common_dates, ]
  
  primary_returns <-
    primary_returns[!primary_returns$Date %in%
                      excluded_common_dates, ]
  
  extended_levels <-
    extended_levels[!extended_levels$Date %in%
                      excluded_common_dates, ]
  
  extended_returns <-
    extended_returns[!extended_returns$Date %in%
                       excluded_common_dates, ]
  
  stats_for <- function(rets, sample_name) {
    rows <- lapply(setdiff(names(rets), "Date"), function(n) {
      p <- panel_stats(rets[[n]], rets$Date)
      p$Symbol <- n
      p$Sample <- sample_name
      p
    })
    z <- do.call(rbind, rows)
    rownames(z) <- NULL
    z[, c("Sample", "Symbol", setdiff(names(z), c("Sample", "Symbol")))]
  }
  performance <- rbind(
    stats_for(primary_returns, "Primary common sample"),
    stats_for(extended_returns, "Extended sample without CLL")
  )
  
  # Capture metrics use SPY daily simple returns as the market comparator.
  capture_for <- function(rets, sample_name) {
    spy <- exp(rets$SPY) - 1
    rows <- lapply(setdiff(names(rets), c("Date", "SPY")), function(n) {
      rr <- exp(rets[[n]]) - 1
      ok <- is.finite(spy) &
        is.finite(rr)
      up <- ok & spy > 0
      down <- ok & spy < 0
      data.frame(
        Sample = sample_name,
        Symbol = n,
        UpsideCapture = if (any(up))
          sum(rr[up]) / sum(spy[up])
        else
          NA_real_,
        DownsideCapture = if (any(down))
          sum(rr[down]) / sum(spy[down])
        else
          NA_real_,
        UpDayHitRate = if (any(up))
          mean(rr[up] > 0)
        else
          NA_real_,
        DownDayProtectionRate = if (any(down))
          mean(rr[down] > spy[down])
        else
          NA_real_,
        stringsAsFactors = FALSE
      )
    })
    do.call(rbind, rows)
  }
  capture <- rbind(
    capture_for(primary_returns, "Primary common sample"),
    capture_for(extended_returns, "Extended sample without CLL")
  )
  
  # Protection ratios are calculated only when CAGR sacrifice versus SPY is positive.
  protection <- lapply(unique(performance$Sample), function(sn) {
    z <- performance[performance$Sample == sn, ]
    spy <- z[z$Symbol == "SPY", ]
    z <- z[z$Symbol != "SPY", ]
    sacrifice <- spy$CAGR - z$CAGR
    z$CAGRSacrificeVsSPY <- sacrifice
    z$ExpectedShortfallImprovement <- z$ExpectedShortfall95 - spy$ExpectedShortfall95
    z$DrawdownImprovement <- abs(spy$MaximumDrawdown) - abs(z$MaximumDrawdown)
    z$ProtectionEfficiencyRatio <- ifelse(sacrifice > 0,
                                          z$ExpectedShortfallImprovement / sacrifice,
                                          NA_real_)
    z$DrawdownEfficiencyRatio <- ifelse(sacrifice > 0, z$DrawdownImprovement /
                                          sacrifice, NA_real_)
    z[, c(
      "Sample",
      "Symbol",
      "CAGRSacrificeVsSPY",
      "ExpectedShortfallImprovement",
      "DrawdownImprovement",
      "ProtectionEfficiencyRatio",
      "DrawdownEfficiencyRatio"
    )]
  })
  protection <- do.call(rbind, protection)
  
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  saveRDS(
    primary_levels,
    file.path(
      dirname(output_dir),
      "../data/processed/common_levels_primary.rds"
    )
  )
  saveRDS(
    primary_returns,
    file.path(
      dirname(output_dir),
      "../data/processed/common_returns_primary.rds"
    )
  )
  saveRDS(
    extended_levels,
    file.path(
      dirname(output_dir),
      "../data/processed/common_levels_extended.rds"
    )
  )
  saveRDS(
    extended_returns,
    file.path(
      dirname(output_dir),
      "../data/processed/common_returns_extended.rds"
    )
  )
  utils::write.csv(performance,
                   file.path(output_dir, "common_sample_performance.csv"),
                   row.names = FALSE)
  utils::write.csv(capture,
                   file.path(output_dir, "upside_downside_capture.csv"),
                   row.names = FALSE)
  utils::write.csv(protection,
                   file.path(output_dir, "protection_efficiency.csv"),
                   row.names = FALSE)
  
  exclusion_audit <-
    data.frame(
      Date =
        as.Date(c(
          "2009-10-16", "2013-03-11", "2013-03-12"
        )),
      Series =
        c("CLL", "BXY", "BXY"),
      Reason =
        c(
          paste(
            "Unexplained published-index level discontinuity:",
            "592.60 on 2009-10-15 to 475.17 on 2009-10-16."
          ),
          paste(
            "Unexplained temporary published-index level disturbance;",
            "daily return approximately -25.58%."
          ),
          paste(
            "Reversal of the unexplained 2013-03-11 BXY disturbance;",
            "daily return approximately +34.56%."
          )
        ),
      Treatment =
        c(
          paste(
            "Date excluded from every series in the common sample;",
            "raw Cboe source retained unchanged."
          ),
          paste(
            "Date excluded from every series in both comparison samples;",
            "raw Cboe source retained unchanged."
          ),
          paste(
            "Date excluded from every series in both comparison samples;",
            "raw Cboe source retained unchanged."
          )
        ),
      stringsAsFactors =
        FALSE
    )
  
  utils::write.csv(
    exclusion_audit,
    file.path(output_dir, "common_sample_exclusions.csv"),
    row.names = FALSE
  )
  
  list(
    primary_levels = primary_levels,
    primary_returns = primary_returns,
    extended_levels = extended_levels,
    extended_returns = extended_returns,
    performance = performance,
    capture = capture,
    protection = protection,
    exclusions = exclusion_audit
  )
}
