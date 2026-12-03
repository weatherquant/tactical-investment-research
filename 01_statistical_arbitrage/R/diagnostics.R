# =============================================================================
# STATISTICAL DIAGNOSTICS
# Adaptive Statistical Arbitrage
# =============================================================================


# -----------------------------------------------------------------------------
# Mean-reversion half-life
# -----------------------------------------------------------------------------

estimate_half_life <- function(spread) {
  
  s <-
    as.numeric(
      stats::na.omit(spread)
    )
  
  if (length(s) < 30L) {
    return(NA_real_)
  }
  
  lagged_spread <-
    head(s, -1L)
  
  delta_spread <-
    diff(s)
  
  fit <-
    stats::lm(
      delta_spread ~ lagged_spread
    )
  
  lambda <-
    unname(
      stats::coef(fit)[2]
    )
  
  if (!is.finite(lambda)) {
    return(NA_real_)
  }
  
  if (lambda >= 0) {
    return(Inf)
  }
  
  -log(2) / lambda
}


# -----------------------------------------------------------------------------
# Augmented Dickey-Fuller diagnostic
# -----------------------------------------------------------------------------

adf_diagnostic <- function(spread,
                           lags = 5L) {
  
  s <-
    as.numeric(
      stats::na.omit(spread)
    )
  
  if (length(s) < 50L) {
    stop(
      "Insufficient observations for ADF diagnostic."
    )
  }
  
  test <-
    urca::ur.df(
      s,
      type = "drift",
      lags = lags,
      selectlags = "AIC"
    )
  
  data.frame(
    
    ADFStatistic =
      unname(
        test@teststat[1]
      ),
    
    CriticalValue1Percent =
      unname(
        test@cval[1, "1pct"]
      ),
    
    CriticalValue5Percent =
      unname(
        test@cval[1, "5pct"]
      ),
    
    CriticalValue10Percent =
      unname(
        test@cval[1, "10pct"]
      )
  )
}


# -----------------------------------------------------------------------------
# Rolling correlation
# -----------------------------------------------------------------------------

rolling_correlation <- function(y,
                                x,
                                window = 60L) {
  
  y <- as.numeric(y)
  x <- as.numeric(x)
  
  zoo::rollapplyr(
    cbind(y, x),
    width = window,
    FUN = function(z) {
      stats::cor(
        z[, 1],
        z[, 2],
        use = "complete.obs"
      )
    },
    by.column = FALSE,
    fill = NA
  )
}