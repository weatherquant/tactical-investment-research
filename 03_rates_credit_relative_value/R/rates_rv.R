lag_vec <- function(x, k = 1L)
  c(rep(NA_real_, k), head(x, -k))
rolling_z <- function(x, w = 252L, min_obs = 126L) {
  o <- rep(NA_real_, length(x))
  for (i in seq_along(x)) {
    y <- x[max(1L, i - w + 1L):i]
    y <- y[is.finite(y)]
    if (length(y) >= min_obs &&
        stats::sd(y) > 0)
      o[i] <- (x[i] - mean(y)) / stats::sd(y)
  }
  o
}

make_etf_return_wide <- function(etf) {
  pieces <- lapply(split(etf, etf$Symbol), function(x) {
    x <- x[order(x$Date), ]
    x$Return <- c(NA_real_, diff(log(x$Adjusted)))
    x[, c("Date", "Symbol", "Return")]
  })
  reshape(
    do.call(rbind, pieces),
    idvar = "Date",
    timevar = "Symbol",
    direction = "wide"
  )
}

rolling_beta <- function(y,
                         x,
                         window = 252L,
                         min_obs = 126L) {
  o <- rep(NA_real_, length(y))
  
  for (i in seq_along(y)) {
    a <- max(1L, i - window + 1L)
    yy <- y[a:i]
    xx <- x[a:i]
    ok <- is.finite(yy) & is.finite(xx)
    if (sum(ok) >= min_obs &&
        stats::var(xx[ok]) > 0)
      o[i] <- stats::cov(yy[ok], xx[ok]) / stats::var(xx[ok])
  }
  o
}

build_rates_rv_panel <- function(paper3_data) {
  
  # ---------------------------------------------------------------------------
  # Build ETF return matrix
  # ---------------------------------------------------------------------------
  
  r <-
    make_etf_return_wide(
      paper3_data$etf
    )
  
  names(r) <-
    sub(
      "Return\\.",
      "",
      names(r)
    )
  
  # ---------------------------------------------------------------------------
  # Merge ETF returns with Treasury curve data
  # ---------------------------------------------------------------------------
  
  x <-
    merge(
      r,
      paper3_data$treasury_features,
      by = "Date",
      all = FALSE
    )
  
  x <-
    x[
      order(x$Date),
    ]
  
  # ---------------------------------------------------------------------------
  # Estimate rolling hedge ratios
  # ---------------------------------------------------------------------------
  
  x$Beta_TLT_IEF <-
    rolling_beta(
      x$TLT,
      x$IEF
    )
  
  x$Beta_IEF_SHY <-
    rolling_beta(
      x$IEF,
      x$SHY
    )
  
  # ---------------------------------------------------------------------------
  # Rebalance hedge ratios monthly
  #
  # The rolling beta is estimated continuously, but the executable hedge ratio
  # is only reset when a new calendar month begins.
  # ---------------------------------------------------------------------------
  
  month_id <-
    format(
      x$Date,
      "%Y-%m"
    )
  
  rebalance_monthly <- function(
    beta,
    month_id
  ) {
    
    output <-
      rep(
        NA_real_,
        length(beta)
      )
    
    previous_month <-
      NA_character_
    
    active_beta <-
      NA_real_
    
    for (i in seq_along(beta)) {
      
      if (
        is.na(previous_month) ||
        month_id[i] != previous_month
      ) {
        
        if (
          is.finite(
            beta[i]
          )
        ) {
          
          active_beta <-
            beta[i]
        }
        
        previous_month <-
          month_id[i]
      }
      
      output[i] <-
        active_beta
    }
    
    output
  }
  
  x$Beta_TLT_IEF <-
    rebalance_monthly(
      x$Beta_TLT_IEF,
      month_id
    )
  
  x$Beta_IEF_SHY <-
    rebalance_monthly(
      x$Beta_IEF_SHY,
      month_id
    )
  
  # ---------------------------------------------------------------------------
  # TLT / IEF spread
  #
  # Gross-normalised so:
  #
  # |Weight_TLT| + |Weight_IEF_Hedge| = 1
  # ---------------------------------------------------------------------------
  
  x$Weight_TLT <-
    1 /
    (
      1 +
        abs(
          x$Beta_TLT_IEF
        )
    )
  
  x$Weight_IEF_Hedge <-
    -x$Beta_TLT_IEF /
    (
      1 +
        abs(
          x$Beta_TLT_IEF
        )
    )
  
  x$Ret_TLT_IEF <-
    x$Weight_TLT *
    x$TLT +
    x$Weight_IEF_Hedge *
    x$IEF
  
  # ---------------------------------------------------------------------------
  # IEF / SHY spread
  #
  # Gross-normalised so:
  #
  # |Weight_IEF| + |Weight_SHY_Hedge| = 1
  # ---------------------------------------------------------------------------
  
  x$Weight_IEF <-
    1 /
    (
      1 +
        abs(
          x$Beta_IEF_SHY
        )
    )
  
  x$Weight_SHY_Hedge <-
    -x$Beta_IEF_SHY /
    (
      1 +
        abs(
          x$Beta_IEF_SHY
        )
    )
  
  x$Ret_IEF_SHY <-
    x$Weight_IEF *
    x$IEF +
    x$Weight_SHY_Hedge *
    x$SHY
  
  # ---------------------------------------------------------------------------
  # Treasury curve signals
  # ---------------------------------------------------------------------------
  
  x$Signal_TLT_IEF <-
    rolling_z(
      x$Slope_30_5
    )
  
  x$Signal_IEF_SHY <-
    rolling_z(
      x$Slope_10_2
    )
  
  x
}