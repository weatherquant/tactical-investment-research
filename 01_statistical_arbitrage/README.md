# Adaptive Statistical Arbitrage in R

A portfolio-ready research project demonstrating pair selection, cointegration diagnostics, rolling and Kalman hedge ratios, walk-forward signal construction, transaction costs, risk controls, and graphical analysis.

## Research question

Can a transparent, regime-aware relative-value process identify temporary dislocations between economically related liquid securities without relying on broad market direction?

## Important interpretation

This is a research demonstration, not investment advice. Results are hypothetical and sensitive to data quality, trading costs, borrow availability, execution assumptions, parameter choice, structural breaks and selection bias.

## Repository structure

- `paper/paper.qmd`: full demonstration-paper outline
- `R/functions.R`: data, estimation, signal, backtest and reporting functions
- `R/run_analysis.R`: end-to-end reproducible analysis
- `config.R`: research parameters
- `output/figures`: generated charts
- `output/tables`: generated diagnostics and performance tables

## Quick start

1. Install R and RStudio.
2. Open the project directory.
3. Run:

```r
source("R/run_analysis.R")
```

4. Render the paper after installing Quarto:

```r
quarto::quarto_render("paper/paper.qmd")
```

## Default demonstration

The default pair is XOM/CVX. This is only an illustrative starting point. The research process should subsequently test a pre-defined liquid universe and use training-only pair selection.

## Core safeguards

- Signals use lagged information.
- Hedge ratios and spread moments are estimated on rolling historical windows.
- Costs are charged on changes in gross position.
- A stop-z and maximum holding period limit exposure to broken relationships.
- Performance is shown gross and net of stated costs.
- The paper explicitly reports failure modes and sensitivity analysis.
