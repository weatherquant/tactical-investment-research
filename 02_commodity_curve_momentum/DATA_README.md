# Paper 2 Data Layer

## Modes

- `empirical`: retain only markets with complete downloaded curves.
- `hybrid`: use complete empirical curves where available and synthetic curves for whole missing markets.
- `synthetic`: use the controlled synthetic panel only.

Synthetic observations are always labelled `synthetic_calibrated`. The code never fills isolated empirical values with synthetic values while retaining an empirical label.

## Credentials

Set a local environment variable named `NASDAQ_DATA_LINK_API_KEY`. Never commit the key.

## Build

```r
source("02_commodity_curve_momentum/R/build_data_layer.R")
commodity_data <- build_commodity_data_layer()
```

## Outputs

- `data/processed/commodity_curve_panel.rds`
- `data/synthetic/synthetic_curve_panel.rds`
- `output/tables/curve_coverage.csv`
- `output/tables/data_provenance.csv`
- `output/tables/empirical_download_report.csv`
- `output/tables/data_manifest.csv`

## Research integrity

The synthetic generator is a controlled technical experiment, not historical exchange data. Public reporting must separate empirical and synthetic results.
