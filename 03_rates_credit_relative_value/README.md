# From Yield Curves to Credit Spreads

## An Investable Fixed-Income ETF Relative-Value Study

Paper 3 of the Tactical Investment Research series.

This project asks whether Treasury-curve and corporate-credit signals survive translation into real ETF trades after hedge estimation, gross normalisation, execution lags and transaction costs.

## Executable instruments

- SHY: short-duration US Treasury ETF
- IEF: intermediate-duration US Treasury ETF
- TLT: long-duration US Treasury ETF
- LQD: investment-grade corporate bond ETF
- HYG: high-yield corporate bond ETF

Treasury yields and corporate option-adjusted spreads are used as information variables. They are not treated as directly executable instruments.

## Main findings

### Treasury relative value
Broad null result. Slope, curvature, curve transitions, carry and volatility-conditioned carry fail to generate compelling net returns in the tested hedged ETF implementations.

### High-yield credit
Broad null result. HY spread value, HY-minus-IG relative value and spread-improvement signals fail in HYG/LQD after costs.

### Investment-grade credit
Preliminary positive evidence. A combined IG OAS value-and-improvement signal applied to a hedged LQD/IEF pair is modestly positive. Monthly signal rebalancing is the preferred implementation because it substantially reduces turnover and remains positive when transaction costs are doubled.

The result is best interpreted as a low-turnover credit-risk overlay, not a high-return standalone alpha strategy.

## Publication build

After running the analysis objects in R:

1. Source `R/research_plots.R` to generate the publication figures.
2. Render `paper/paper.qmd` with Quarto.
3. Copy the self-contained `paper.html` to `docs/rates-credit-relative-value/index.html` for GitHub Pages.

## Data note

Publicly accessible credit OAS history is shorter than the ETF and Treasury histories. Paper 3 explicitly separates the long-sample rates evidence from the recent-sample credit evidence.

## Disclaimer

Research demonstration only. Not investment advice.
