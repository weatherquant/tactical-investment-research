# Paper 5: The Cost of Protection

## Data feasibility layer

This package establishes what can be studied with observed data before any option-overlay strategy is designed.

### Observed public benchmark layer

The downloader tests Cboe public historical index CSV endpoints for:

- BXM: at-the-money buy-write;
- PUT: cash-secured put-write;
- PPUT: 5% out-of-the-money put protection;
- CLL: 95-110 collar;
- CLLZ: zero-cost put-spread collar;
- BXY: 2% out-of-the-money buy-write;
- BXMD: 30-delta buy-write.

Endpoint availability is audited rather than assumed. Failed downloads are recorded and do not stop the rest of the build.

### What this layer does not do

- It does not fabricate historical option prices.
- It does not claim that published strategy-index levels are directly investable.
- It does not reconstruct benchmark rolls without constituent/roll inputs.
- It does not redistribute commercial Cboe DataShop data.
- It does not yet select a preferred overlay.

### First run

```r
install.packages("yfhist")
source("05_option_overlays/R/build_data_feasibility.R")
option_feasibility <- build_option_overlay_feasibility()
option_feasibility$cboe_audit
option_feasibility$coverage
```

### Decision gate

After the first run:

1. retain all Cboe benchmarks whose public history downloads successfully;
2. establish the common observed sample;
3. compare those observed strategy indices with an investable equity proxy;
4. decide whether Paper 5 is primarily an observed benchmark study or a benchmark-validated option replication experiment.
