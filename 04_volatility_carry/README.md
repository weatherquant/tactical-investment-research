# Volatility Carry Without the Blow-Up

Paper 4 data and investability layer.

## Sources

- Cboe public historical CSVs for VIX-family indices.
- Cboe daily settlement CSV endpoint for actual VX futures contract settlements.
- Yahoo Finance via `yfhist` for SPY adjusted prices used to estimate realised volatility.

## Important design choices

- Spot VIX is never treated as tradable.
- Futures are retained by contract and expiry before any continuous series is created.
- Weekly VX contracts are excluded from the initial monthly-contract curve.
- Settlement downloads are cached by date and resumed in batches.
- Raw Cboe files and processed RDS data are excluded from Git.

## First run

```r
install.packages("yfhist")
source("04_volatility_carry/R/build_data_layer.R")
volatility_data <- build_volatility_data_layer()
```

The default settlement updater downloads at most 250 missing business dates per run. Re-run the same function to extend the cache backwards until the requested history is complete.
