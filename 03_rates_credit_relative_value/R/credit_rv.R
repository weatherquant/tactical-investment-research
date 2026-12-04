# Paper 3: investable credit ETF relative-value panel.

credit_return_wide <- function(etf) {
  p <- lapply(split(etf, etf$Symbol), function(x) {
    x <- x[order(x$Date), ]
    x$Return <- c(NA_real_, diff(log(x$Adjusted)))
    x[, c("Date", "Symbol", "Return")]
  })
  y <- reshape(
    do.call(rbind, p),
    idvar = "Date",
    timevar = "Symbol",
    direction = "wide"
  )
  names(y) <- sub("Return\\.", "", names(y))
  y
}

monthly_hold <- function(beta, dates) {
  m <- format(dates, "%Y-%m")
  out <- rep(NA_real_, length(beta))
  active <- NA_real_
  old <- NA_character_
  for (i in seq_along(beta)) {
    if (is.na(old) ||
        m[i] != old) {
      if (is.finite(beta[i]))
        active <- beta[i]
      old <- m[i]
    }
    out[i] <- active
  }
  out
}

build_credit_rv_panel <- function(paper3_data) {
  r <- credit_return_wide(paper3_data$etf)
  x <- merge(r,
             paper3_data$credit_features,
             by = "Date",
             all = FALSE)
  x <- x[order(x$Date), ]
  
  # Point-in-time return hedges subsequently held fixed inside each month.
  x$Beta_HYG_LQD <- monthly_hold(rolling_beta(x$HYG, x$LQD, window = 126L, min_obs =
                                                63L), x$Date)
  x$Beta_LQD_IEF <- monthly_hold(rolling_beta(x$LQD, x$IEF, window = 126L, min_obs =
                                                63L), x$Date)
  
  # 100% gross-normalised pair weights.
  x$W_HYG <- 1 / (1 + abs(x$Beta_HYG_LQD))
  x$W_LQD_Hedge <- -x$Beta_HYG_LQD / (1 + abs(x$Beta_HYG_LQD))
  x$W_LQD <- 1 / (1 + abs(x$Beta_LQD_IEF))
  x$W_IEF_Hedge <- -x$Beta_LQD_IEF / (1 + abs(x$Beta_LQD_IEF))
  
  # Signals are supplied from the already point-in-time credit feature layer.
  x$Z_IG_Value <-
    rolling_z(x$IG_OAS, 252, 126)
  
  x$Z_IG_Improvement <-
    -rolling_z(x$IG_Change21, 252, 126)
  x$Z_HY_Value <- x$HY_ValueZ
  x$Z_HYIG_Value <- x$HY_IG_Z
  x$Z_HY_Improvement <- x$HY_ImprovementZ
  x$Z_HY_ValueImprovement <- rowMeans(cbind(x$Z_HY_Value, x$Z_HY_Improvement), na.rm =
                                        TRUE)
  x$Z_HY_ValueImprovement[!is.finite(x$Z_HY_ValueImprovement)] <- NA_real_
  x$Z_IG_ValueImprovement <- rowMeans(cbind(x$Z_IG_Value, x$Z_IG_Improvement), na.rm =
                                        TRUE)
  x$Z_IG_ValueImprovement[!is.finite(x$Z_IG_ValueImprovement)] <- NA_real_
  x
}
