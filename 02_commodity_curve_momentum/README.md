# Carry-Conditioned Curve Reversal

**A controlled long/short commodity futures experiment**

This project investigates whether structural information in the level of a commodity futures curve should be distinguished from short-horizon changes in that curve.

> **Data disclosure:** this is a synthetic calibrated experiment, not a historical backtest. Results demonstrate recovery of an assumed data-generating mechanism and must not be interpreted as realised historical alpha.

## Research finding

The initial Carry + Momentum + Curve Momentum specification fails. Signal decomposition shows that under the simulated process:

- carry is modestly positive;
- price momentum is approximately neutral;
- curve momentum is strongly negative;
- curve reversal is strongly positive;
- equal-weight Carry + Curve Reversal is the strongest frozen specification.

Across 100 independent synthetic histories, the selected specification produces positive CAGR in all simulations, with median CAGR of 25.01%, median Sharpe of 1.45 and median maximum drawdown of -23.36%. These statistics are conditional on the simulation design.

## Strategy

The selected signal is

`0.5 * z(carry) - 0.5 * z(curve momentum)`

implemented through a cross-sectionally neutral commodity portfolio with volatility scaling, commodity and sector caps, and transaction costs.

## Universe

Energy, grains, softs and metals across 14 synthetic commodity markets and three futures-curve points.

## Reproduce

Run the data layer, strategy comparison, 100-seed robustness analysis, attribution and publication charts from the repository root. Generated RDS data are intentionally excluded from Git; tables and research figures can be regenerated from source.

## Research paper

Render `paper/paper.qmd` after generating the research figures.

## Disclaimer

Synthetic research demonstration only. Not investment advice and not historical performance.
