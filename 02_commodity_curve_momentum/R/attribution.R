# =============================================================================
# PAPER 2 ATTRIBUTION
# Carry-Conditioned Curve Reversal
# =============================================================================

summarise_return_series <- function(r, annualisation = 252) {
  r <- r[is.finite(r)]
  if (!length(r)) return(data.frame(CAGR=NA_real_, AnnualisedVolatility=NA_real_, Sharpe=NA_real_, MaximumDrawdown=NA_real_, Observations=0L))
  wealth <- cumprod(1 + r)
  vol <- stats::sd(r) * sqrt(annualisation)
  dd <- wealth / cummax(wealth) - 1
  data.frame(
    CAGR = tail(wealth, 1)^(annualisation / length(r)) - 1,
    AnnualisedVolatility = vol,
    Sharpe = if (is.finite(vol) && vol > 0) mean(r) / stats::sd(r) * sqrt(annualisation) else NA_real_,
    MaximumDrawdown = min(dd, na.rm = TRUE),
    Observations = length(r)
  )
}

build_ccr_result <- function(strategy_comparison) {
  strategy_comparison$results[["CarryCurveReversal"]]
}

commodity_attribution <- function(ccr_result) {
  d <- ccr_result$backtest$detail
  rows <- lapply(split(d, d$Symbol), function(x) {
    data.frame(
      Symbol = x$Symbol[1],
      GrossContribution = sum(x$GrossContribution, na.rm = TRUE),
      TransactionCost = sum(x$Cost, na.rm = TRUE),
      NetContribution = sum(x$NetContribution, na.rm = TRUE),
      AverageAbsoluteWeight = mean(abs(x$HeldWeight), na.rm = TRUE),
      AverageTurnover = mean(x$Turnover, na.rm = TRUE),
      PositiveContributionRate = mean(x$NetContribution > 0, na.rm = TRUE)
    )
  })
  out <- do.call(rbind, rows); rownames(out) <- NULL
  out[order(out$NetContribution, decreasing = TRUE), ]
}

sector_attribution <- function(ccr_result) {
  d <- ccr_result$backtest$detail
  if (!"sector" %in% names(d)) stop("Sector column missing from detail data.")
  rows <- lapply(split(d, d$sector), function(x) {
    dates <- split(x, x$Date)
    daily <- vapply(dates, function(z) sum(z$NetContribution, na.rm=TRUE), numeric(1))
    stats <- summarise_return_series(daily)
    data.frame(
      Sector = x$sector[1],
      NetContributionSum = sum(x$NetContribution, na.rm = TRUE),
      AverageGrossExposure = mean(vapply(dates, function(z) sum(abs(z$HeldWeight), na.rm=TRUE), numeric(1))),
      CAGR = stats$CAGR,
      AnnualisedVolatility = stats$AnnualisedVolatility,
      Sharpe = stats$Sharpe,
      MaximumDrawdown = stats$MaximumDrawdown
    )
  })
  out <- do.call(rbind, rows); rownames(out) <- NULL
  out[order(out$NetContributionSum, decreasing=TRUE), ]
}

subperiod_performance <- function(ccr_result) {
  d <- ccr_result$backtest$daily
  periods <- data.frame(
    Period = c("2006-2011", "2012-2016", "2017-2021", "2022-2026"),
    Start = as.Date(c("2006-01-01", "2012-01-01", "2017-01-01", "2022-01-01")),
    End = as.Date(c("2011-12-31", "2016-12-31", "2021-12-31", "2026-12-31"))
  )
  rows <- lapply(seq_len(nrow(periods)), function(i) {
    x <- d[d$Date >= periods$Start[i] & d$Date <= periods$End[i], ]
    s <- summarise_return_series(x$NetReturn)
    data.frame(
      Period = periods$Period[i],
      CAGR=s$CAGR, AnnualisedVolatility=s$AnnualisedVolatility,
      Sharpe=s$Sharpe, MaximumDrawdown=s$MaximumDrawdown,
      AverageTurnover=mean(x$Turnover,na.rm=TRUE), Observations=nrow(x)
    )
  })
  do.call(rbind, rows)
}

run_ccr_attribution <- function(strategy_comparison,
                                output_dir="02_commodity_curve_momentum/output/tables") {
  dir.create(output_dir,recursive=TRUE,showWarnings=FALSE)
  ccr <- build_ccr_result(strategy_comparison)
  commodity <- commodity_attribution(ccr)
  sector <- sector_attribution(ccr)
  subperiod <- subperiod_performance(ccr)
  utils::write.csv(commodity,file.path(output_dir,"ccr_commodity_attribution.csv"),row.names=FALSE)
  utils::write.csv(sector,file.path(output_dir,"ccr_sector_attribution.csv"),row.names=FALSE)
  utils::write.csv(subperiod,file.path(output_dir,"ccr_subperiod_performance.csv"),row.names=FALSE)
  list(commodity=commodity,sector=sector,subperiod=subperiod)
}
