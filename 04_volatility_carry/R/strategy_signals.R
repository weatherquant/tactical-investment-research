# Paper 4 frozen, pre-registered volatility strategy signals.
# Signal observed at t; target exposure is applied from t+1.

vx_clip <- function(x,lo,hi) pmin(hi,pmax(lo,x))
vx_lag_strategy <- function(x,k=1L) c(rep(NA_real_,k),head(x,-k))

vx_roll_sd <- function(x,window=21L,min_obs=15L) {
  out <- rep(NA_real_,length(x))
  for(i in seq_along(x)) {
    y <- x[max(1L,i-window+1L):i]
    y <- y[is.finite(y)]
    if(length(y)>=min_obs) out[i] <- stats::sd(y)
  }
  out
}

vx_roll_z <- function(x,window=252L,min_obs=126L) {
  out <- rep(NA_real_,length(x))
  for(i in seq_along(x)) {
    y <- x[max(1L,i-window+1L):i]
    y <- y[is.finite(y)]
    if(length(y)>=min_obs && stats::sd(y)>0 && is.finite(x[i])) out[i] <- (x[i]-mean(y))/stats::sd(y)
  }
  out
}

add_frozen_volatility_signals <- function(vx_panel,target_vol=0.10,max_abs_exposure=1,carry_full_scale=0.10) {
  x <- vx_panel[order(vx_panel$Date),]

  # Point-in-time VX volatility estimate and volatility-targeting scale.
  x$VXVol21 <- vx_roll_sd(x$FuturesReturn,21L,15L)*sqrt(252)
  x$RiskScale <- vx_clip(target_vol/x$VXVol21,0,max_abs_exposure)
  x$VVIX_Z252 <- vx_roll_z(x$VVIX,252L,126L)

  # Frozen state definitions.
  x$CarryPositive <- is.finite(x$CurveSlope) & x$CurveSlope>0
  x$VRPPositive <- is.finite(x$VRPProxy) & x$VRPProxy>0
  x$IndexCurveNormal <- is.finite(x$VIX) & is.finite(x$VIX3M) & x$VIX<x$VIX3M
  x$ShortEndNormal <- is.finite(x$VIX9D) & is.finite(x$VIX) & x$VIX9D<=x$VIX
  x$VolOfVolNormal <- is.finite(x$VVIX_Z252) & x$VVIX_Z252<=1
  x$StressState <- is.finite(x$CurveSlope) & x$CurveSlope<0 &
                   is.finite(x$VIX9D) & is.finite(x$VIX) & x$VIX9D>x$VIX &
                   is.finite(x$VIX3M) & x$VIX>x$VIX3M &
                   is.finite(x$VVIX_Z252) & x$VVIX_Z252>1

  # Raw directional signals. Negative means short VX; positive means long VX.
  sig <- data.frame(
    AlwaysShort = rep(-1,nrow(x)),
    ContangoOnly = ifelse(x$CarryPositive,-1,0),
    ScaledCarry = -vx_clip(x$CurveSlope/carry_full_scale,0,1),
    VRPProxy = ifelse(x$VRPPositive,-1,0),
    CarryPlusVRP = ifelse(x$CarryPositive & x$VRPPositive,-1,0),
    CarryPlusVolRegime = ifelse(x$CarryPositive & x$VRPPositive & x$IndexCurveNormal & x$VolOfVolNormal,-1,0),
    CarryPlusCrashControl = ifelse(x$CarryPositive & x$VRPPositive & x$IndexCurveNormal & x$ShortEndNormal & x$VolOfVolNormal,-1,0),
    CrashControlLongSwitch = ifelse(x$StressState,0.25,ifelse(x$CarryPositive & x$VRPPositive & x$IndexCurveNormal & x$ShortEndNormal & x$VolOfVolNormal,-1,0)),
    stringsAsFactors=FALSE
  )

  # No new position is established when the curve is not executable or risk scale is unavailable.
  for(n in names(sig)) {
    sig[[n]][!x$Executable | !is.finite(x$RiskScale)] <- 0
    x[[paste0("Signal_",n)]] <- sig[[n]]
    x[[paste0("Target_",n)]] <- sig[[n]]*x$RiskScale
  }
  x
}
