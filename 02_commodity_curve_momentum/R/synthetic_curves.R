# =============================================================================
# SYNTHETIC COMMODITY FUTURES CURVES
# Controlled research data calibrated to commodity-like sector dependence.
# These observations are never labelled as empirical.
# =============================================================================

business_dates <- function(start_date, end_date) {
  dates <- seq.Date(as.Date(start_date), as.Date(end_date), by = "day")
  dates[as.POSIXlt(dates)$wday %in% 1:5]
}

nearest_positive_definite <- function(x, epsilon = 1e-8) {
  x <- (x + t(x)) / 2
  eig <- eigen(x, symmetric = TRUE)
  eig$values[eig$values < epsilon] <- epsilon
  y <- eig$vectors %*% diag(eig$values) %*% t(eig$vectors)
  d <- sqrt(diag(y))
  y / outer(d, d)
}

build_return_correlation <- function(universe) {
  n <- nrow(universe)
  corr <- matrix(0.12, n, n, dimnames = list(universe$symbol, universe$symbol))
  diag(corr) <- 1
  sector_corr <- c(Energy = 0.58, Grains = 0.48, Softs = 0.34, Metals = 0.44)
  for (sector in unique(universe$sector)) {
    idx <- which(universe$sector == sector)
    corr[idx, idx] <- sector_corr[[sector]]
    diag(corr)[idx] <- 1
  }
  # Strong physical/economic links within selected subgroups.
  set_pair <- function(a, b, rho) {
    i <- match(a, universe$symbol); j <- match(b, universe$symbol)
    if (!is.na(i) && !is.na(j)) corr[i, j] <<- corr[j, i] <<- rho
  }
  set_pair("WTI", "BRENT", 0.86); set_pair("RBOB", "ULSD", 0.64)
  set_pair("WTI", "RBOB", 0.62); set_pair("WTI", "ULSD", 0.59)
  set_pair("CORN", "WHEAT", 0.53); set_pair("CORN", "SOYBEANS", 0.48)
  set_pair("GOLD", "COPPER", 0.28)
  nearest_positive_definite(corr)
}

simulate_multivariate_t <- function(n, corr, df = 7) {
  z <- matrix(stats::rnorm(n * ncol(corr)), n, ncol(corr))
  L <- chol(corr)
  gaussian <- z %*% L
  scale <- sqrt(df / stats::rchisq(n, df))
  gaussian * scale
}

simulate_synthetic_curves <- function(universe, config) {
  validate_commodity_universe(universe)
  set.seed(config$synthetic_seed)
  dates <- business_dates(config$start_date, config$end_date)
  n_dates <- length(dates); n_assets <- nrow(universe)
  corr <- build_return_correlation(universe)
  shocks <- simulate_multivariate_t(n_dates, corr, df = 7)

  annual_vol <- universe$annual_volatility
  daily_vol <- annual_vol / sqrt(252)
  log_spot <- matrix(NA_real_, n_dates, n_assets)
  carry <- matrix(NA_real_, n_dates, n_assets)
  curvature <- matrix(NA_real_, n_dates, n_assets)
  log_spot[1, ] <- log(universe$synthetic_base_price)
  carry[1, ] <- universe$carry_mean
  curvature[1, ] <- 0

  day_of_year <- as.POSIXlt(dates)$yday + 1
  for (t in 2:n_dates) {
    # Volatility clustering through a common smoothly varying scale.
    stress <- 0.75 + 0.45 * abs(sin(2 * pi * t / 700))
    log_spot[t, ] <- log_spot[t - 1, ] - 0.5 * (daily_vol * stress)^2 +
      daily_vol * stress * shocks[t, ]
    seasonal <- universe$seasonal_amplitude *
      sin(2 * pi * day_of_year[t] / 365.25 + seq_len(n_assets) / 3)
    carry_noise <- stats::rnorm(n_assets, 0, 0.006)
    carry[t, ] <- universe$carry_mean + seasonal +
      universe$carry_persistence * (carry[t - 1, ] - universe$carry_mean) +
      carry_noise
    curvature[t, ] <- 0.96 * curvature[t - 1, ] + stats::rnorm(n_assets, 0, 0.0025)
  }

  pieces <- vector("list", n_assets * length(config$contracts)); k <- 1L
  for (i in seq_len(n_assets)) {
    for (contract_rank in config$contracts) {
      tau <- contract_rank / 12
      # Positive latent carry creates backwardation (decreasing price by maturity).
      log_f <-
        log_spot[, i] -
        carry[, i] * tau +
        curvature[, i] * tau^2
      pieces[[k]] <- data.frame(
        Date = dates,
        Symbol = universe$symbol[i],
        Contract = as.integer(contract_rank),
        MonthsAhead = as.numeric(contract_rank),
        Settlement = exp(log_f),
        Volume = NA_real_,
        OpenInterest = NA_real_,
        Source = "synthetic_calibrated",
        DatasetCode = NA_character_,
        stringsAsFactors = FALSE
      )
      k <- k + 1L
    }
  }
  data <- do.call(rbind, pieces)
  attr(data, "return_correlation_target") <- corr
  attr(data, "seed") <- config$synthetic_seed
  data
}
