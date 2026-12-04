# Publication structure

Copy into the existing repository as follows:

03_rates_credit_relative_value/
  R/research_plots.R
  paper/paper.qmd
  paper/references.bib
  output/figures/main/
  output/figures/appendix/

docs/
  rates-credit-relative-value/
    index.html

## Build

From the repository root in R:

source("03_rates_credit_relative_value/R/research_plots.R")
quarto::quarto_render("03_rates_credit_relative_value/paper/paper.qmd", output_format="html")

Then in PowerShell:

mkdir docs\rates-credit-relative-value -Force
Copy-Item 03_rates_credit_relative_value\paper\paper.html docs\rates-credit-relative-value\index.html -Force

The GitHub Pages URL will follow the repository's existing Pages base path with `/rates-credit-relative-value/` appended.
