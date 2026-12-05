# Paper 4: executable VX futures P&L and roll engine.
# Uses only dates on which CurveComplete == TRUE.

vx_lag <- function(x, k = 1L)
  c(rep(NA_real_, k), head(x, -k))

build_vx_execution_panel <- function(volatility_data,
                                     min_dte = 5L,
                                     roll_dte = 5L) {
  curve <- volatility_data$curve
  features <- volatility_data$features
  if (!nrow(curve) ||
      !nrow(features))
    stop("VX curve/features are empty")
  
  f <- features[, intersect(
    c(
      "Date",
      "VIX",
      "VIX9D",
      "VIX3M",
      "VVIX",
      "RV21",
      "VRPProxy",
      "FrontBasis",
      "CurveSlope",
      "CurveComplete"
    ),
    names(features)
  )]
  c1 <- curve[curve$Contract == 1, c("Date",
                                     "Symbol",
                                     "Expiration",
                                     "Settlement",
                                     "DTE",
                                     "Volume",
                                     "OpenInterest")]
  names(c1)[-1] <- paste0("F1_", names(c1)[-1])
  c2 <- curve[curve$Contract == 2, c("Date",
                                     "Symbol",
                                     "Expiration",
                                     "Settlement",
                                     "DTE",
                                     "Volume",
                                     "OpenInterest")]
  names(c2)[-1] <- paste0("F2_", names(c2)[-1])
  x <- Reduce(function(a, b)
    merge(a, b, by = "Date", all = FALSE), list(f, c1, c2))
  x <- x[order(x$Date), ]
  
  # Roll from first to second monthly contract when the front is close to settlement.
  x$TradeContract <- ifelse(x$F1_DTE <= roll_dte, x$F2_Symbol, x$F1_Symbol)
  x$TradeExpiration <- as.Date(ifelse(x$F1_DTE <= roll_dte, x$F2_Expiration, x$F1_Expiration),
                               origin = "1970-01-01")
  x$TradeSettlement <- ifelse(x$F1_DTE <= roll_dte, x$F2_Settlement, x$F1_Settlement)
  x$TradeDTE <- ifelse(x$F1_DTE <= roll_dte, x$F2_DTE, x$F1_DTE)
  x$TradeVolume <- ifelse(x$F1_DTE <= roll_dte, x$F2_Volume, x$F1_Volume)
  x$TradeOpenInterest <- ifelse(x$F1_DTE <= roll_dte, x$F2_OpenInterest, x$F1_OpenInterest)
  
  # A date is executable only when the curve passed completeness checks.
  x$Executable <- isTRUE(FALSE)
  x$ContractGap <-
    x$F2_DTE -
    x$F1_DTE
  
  x$Executable <-
    !is.na(x$CurveComplete) &
    x$CurveComplete &
    is.finite(x$TradeSettlement) &
    x$TradeSettlement > 0 &
    x$F1_DTE >= 0 &
    x$F1_DTE <= 40 &
    x$F2_DTE > x$F1_DTE &
    x$F2_DTE <= 75 &
    x$ContractGap >= 20 &
    x$ContractGap <= 45 &
    x$TradeDTE >= min_dte &
    x$TradeDTE <= 45
  x
}

# Return of holding yesterday's selected futures contract to today's settlement.
# Contract-aware: obtains today's price for the exact contract held yesterday.
build_vx_contract_returns <- function(execution_panel, futures) {
  x <- execution_panel[order(execution_panel$Date), ]
  fut <- futures[, c("TradeDate", "Symbol", "Settlement")]
  names(fut) <- c("Date", "HeldContract", "TodayHeldSettlement")
  
  x$HeldContract <- vx_lag(x$TradeContract)
  x$PriorSettlement <- vx_lag(x$TradeSettlement)
  x$PriorExecutable <- vx_lag(x$Executable)
  
  x <- merge(x,
             fut,
             by = c("Date", "HeldContract"),
             all.x = TRUE)
  x <- x[order(x$Date), ]
  x$FuturesReturn <- x$TodayHeldSettlement / x$PriorSettlement - 1
  x$FuturesReturn[!x$PriorExecutable |
                    !is.finite(x$FuturesReturn)] <- NA_real_
  x$RollDay <- !is.na(x$HeldContract) &
    !is.na(x$TradeContract) & x$HeldContract != x$TradeContract
  x
}

vx_engine_diagnostics <- function(panel) {
  valid <- is.finite(panel$FuturesReturn)
  data.frame(
    Metric = c(
      "Panel first date",
      "Panel last date",
      "Executable dates",
      "Return observations",
      "Roll days",
      "Missing held-contract prices",
      "Median trade DTE",
      "Median trade volume",
      "Median open interest"
    ),
    Value = c(
      as.character(min(panel$Date)),
      as.character(max(panel$Date)),
      sum(panel$Executable, na.rm = TRUE),
      sum(valid),
      sum(panel$RollDay, na.rm = TRUE),
      sum(
        panel$PriorExecutable &
          !is.finite(panel$TodayHeldSettlement),
        na.rm = TRUE
      ),
      median(panel$TradeDTE[panel$Executable], na.rm = TRUE),
      median(panel$TradeVolume[panel$Executable], na.rm = TRUE),
      median(panel$TradeOpenInterest[panel$Executable], na.rm = TRUE)
    ),
    stringsAsFactors = FALSE
  )
}
