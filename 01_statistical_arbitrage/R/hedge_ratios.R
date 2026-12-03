# =============================================================================
# HEDGE RATIO ESTIMATION
# Adaptive Statistical Arbitrage
# =============================================================================


# -----------------------------------------------------------------------------
# Rolling OLS
# -----------------------------------------------------------------------------

rolling_ols <- function(y,
                        x,
                        window = 252L) {
  
  y <- as.numeric(y)
  x <- as.numeric(x)
  
  n <- length(y)
  
  if (length(x) != n) {
    stop("x and y must have equal length.")
  }
  
  alpha <- rep(NA_real_, n)
  beta  <- rep(NA_real_, n)
  
  for (i in seq_len(n)) {
    
    if (i < window) {
      next
    }
    
    idx <- (i - window + 1L):i
    
    fit <- stats::lm(
      y[idx] ~ x[idx]
    )
    
    alpha[i] <-
      unname(stats::coef(fit)[1])
    
    beta[i] <-
      unname(stats::coef(fit)[2])
  }
  
  data.frame(
    alpha = alpha,
    beta = beta
  )
}


# -----------------------------------------------------------------------------
# Kalman-filter hedge ratio
#
# observation equation:
#
# y_t = alpha_t + beta_t x_t + epsilon_t
#
# state vector:
#
# theta_t = [alpha_t, beta_t]'
#
# State parameters evolve as a random walk.
# -----------------------------------------------------------------------------

kalman_hedge_ratio <- function(y,
                               x,
                               delta = 1e-5,
                               observation_variance = 1e-3) {
  
  y <- as.numeric(y)
  x <- as.numeric(x)
  
  n <- length(y)
  
  if (length(x) != n) {
    stop("x and y must have equal length.")
  }
  
  theta <- c(0, 1)
  
  P <- diag(1, 2)
  
  Q <-
    delta / (1 - delta) *
    diag(1, 2)
  
  alpha <- rep(NA_real_, n)
  beta <- rep(NA_real_, n)
  
  innovation <- rep(NA_real_, n)
  innovation_sd <- rep(NA_real_, n)
  
  for (t in seq_len(n)) {
    
    F_t <-
      matrix(
        c(1, x[t]),
        nrow = 1
      )
    
    # Prediction step
    
    R_t <- P + Q
    
    y_hat <-
      drop(F_t %*% theta)
    
    e_t <-
      y[t] - y_hat
    
    S_t <-
      drop(
        F_t %*%
          R_t %*%
          t(F_t) +
          observation_variance
      )
    
    # Update step
    
    K_t <-
      R_t %*%
      t(F_t) /
      S_t
    
    theta <-
      theta +
      drop(K_t) * e_t
    
    P <-
      R_t -
      K_t %*%
      F_t %*%
      R_t
    
    alpha[t] <-
      theta[1]
    
    beta[t] <-
      theta[2]
    
    innovation[t] <-
      e_t
    
    innovation_sd[t] <-
      sqrt(S_t)
  }
  
  data.frame(
    alpha = alpha,
    beta = beta,
    innovation = innovation,
    innovation_sd = innovation_sd
  )
}