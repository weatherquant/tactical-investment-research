# =============================================================================
# RESEARCH AND APPENDIX FIGURES
# Adaptive Statistical Arbitrage
#
# Run from the root of tactical-investment-research after the Paper 1 analysis
# objects have been created in the current R session.
# =============================================================================

required_plot_packages <- c("ggplot2", "scales")
missing_plot_packages <- required_plot_packages[
  !vapply(required_plot_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_plot_packages) > 0L) {
  stop(paste("Missing packages:", paste(missing_plot_packages, collapse = ", ")))
}

figure_root <- "01_statistical_arbitrage/output/figures"
main_dir <- file.path(figure_root, "main")
appendix_dir <- file.path(figure_root, "appendix")
dir.create(main_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(appendix_dir, recursive = TRUE, showWarnings = FALSE)

theme_research <- function() {
  ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = 13),
      plot.subtitle = ggplot2::element_text(colour = "grey35"),
      legend.position = "bottom",
      panel.grid.minor = ggplot2::element_blank()
    )
}

save_plot <- function(plot, filename, width = 9, height = 5.2) {
  ggplot2::ggsave(filename, plot, width = width, height = height, dpi = 220)
}

# =============================================================================
# MAIN FIGURES
# =============================================================================

# 1. Formation diagnostics
p1_data <- screening_results
p1_data$Selected <- p1_data$pair_id %in% selected_pairs$pair_id
p1 <- ggplot2::ggplot(
  p1_data,
  ggplot2::aes(
    x = EstimatedHalfLifeDays,
    y = ResidualADFStatistic,
    colour = economic_group,
    size = abs(ReturnCorrelation)
  )
) +
  ggplot2::geom_point(alpha = 0.75) +
  ggplot2::geom_point(
    data = p1_data[p1_data$Selected, , drop = FALSE],
    shape = 21, fill = NA, colour = "black", stroke = 1.1, size = 4.2,
    inherit.aes = FALSE,
    ggplot2::aes(x = EstimatedHalfLifeDays, y = ResidualADFStatistic)
  ) +
  ggplot2::geom_text(
    data = p1_data[p1_data$Selected, , drop = FALSE],
    ggplot2::aes(label = pair_id),
    size = 3, nudge_y = 0.12, check_overlap = TRUE, show.legend = FALSE
  ) +
  ggplot2::geom_hline(yintercept = -2.86, linetype = "dashed", colour = "grey40") +
  ggplot2::coord_cartesian(xlim = c(0, 750)) +
  ggplot2::labs(
    title = "Formation-period relative-value diagnostics",
    subtitle = "Selected candidates outlined; point size reflects absolute return correlation",
    x = "Estimated mean-reversion half-life (trading days)",
    y = "Residual ADF statistic",
    colour = "Economic group",
    size = "|Correlation|"
  ) + theme_research()
save_plot(p1, file.path(main_dir, "01_formation_diagnostics.png"), 10, 6)

# 2. Validation Sharpe by pair
vp <- validation_results$performance
vp$Pair <- factor(vp$Pair, levels = vp$Pair[order(vp$Sharpe)])
p2 <- ggplot2::ggplot(vp, ggplot2::aes(Pair, Sharpe, fill = Sharpe > 0)) +
  ggplot2::geom_col(width = 0.68, show.legend = FALSE) +
  ggplot2::geom_hline(yintercept = 0, colour = "grey30") +
  ggplot2::coord_flip() +
  ggplot2::scale_fill_manual(values = c("TRUE" = "#166534", "FALSE" = "#B22222")) +
  ggplot2::labs(title = "Out-of-sample validation Sharpe ratio", x = NULL, y = "Sharpe ratio") +
  theme_research()
save_plot(p2, file.path(main_dir, "02_validation_sharpe.png"))

# 3. Validation CAGR vs drawdown
p3 <- ggplot2::ggplot(vp, ggplot2::aes(MaximumDrawdown, CAGR, label = Pair)) +
  ggplot2::geom_hline(yintercept = 0, colour = "grey60") +
  ggplot2::geom_vline(xintercept = 0, colour = "grey60") +
  ggplot2::geom_point(size = 3, colour = "#1F4E79") +
  ggplot2::geom_text(nudge_y = 0.006, check_overlap = TRUE, size = 3.2) +
  ggplot2::scale_x_continuous(labels = scales::label_percent()) +
  ggplot2::scale_y_continuous(labels = scales::label_percent()) +
  ggplot2::labs(title = "Validation return versus drawdown", x = "Maximum drawdown", y = "CAGR") +
  theme_research()
save_plot(p3, file.path(main_dir, "03_validation_return_drawdown.png"))

# 4. Exit reason anatomy
exit_table <- as.data.frame(table(
  trade_analysis$combined_ledger$Pair,
  trade_analysis$combined_ledger$ExitReason
))
names(exit_table) <- c("Pair", "ExitReason", "Trades")
exit_table <- exit_table[exit_table$Trades > 0, , drop = FALSE]
p4 <- ggplot2::ggplot(exit_table, ggplot2::aes(Pair, Trades, fill = ExitReason)) +
  ggplot2::geom_col() +
  ggplot2::coord_flip() +
  ggplot2::labs(title = "Trade failure anatomy", subtitle = "Exit reason by pre-selected pair", x = NULL, y = "Number of trades", fill = "Exit reason") +
  theme_research()
save_plot(p4, file.path(main_dir, "04_trade_exit_anatomy.png"))

# 5. Validation portfolio NAV
portfolio_returns <- merge(
  validation_portfolios$equal_weight$returns,
  validation_portfolios$inverse_volatility$returns,
  all = FALSE
)
colnames(portfolio_returns) <- c("Equal Weight", "Formation Inverse Volatility")
wealth <- apply(1 + as.matrix(portfolio_returns), 2, cumprod)
wealth_df <- data.frame(Date = zoo::index(portfolio_returns), wealth, check.names = FALSE)
wealth_long <- reshape(
  wealth_df,
  varying = names(wealth_df)[-1],
  v.names = "NAV",
  timevar = "Portfolio",
  times = names(wealth_df)[-1],
  direction = "long"
)
p5 <- ggplot2::ggplot(wealth_long, ggplot2::aes(Date, NAV, colour = Portfolio)) +
  ggplot2::geom_line(linewidth = 0.8) +
  ggplot2::labs(title = "Validation portfolio NAV", subtitle = "All eight formation-selected pairs retained", x = NULL, y = "Growth of $1", colour = NULL) +
  theme_research()
save_plot(p5, file.path(main_dir, "05_validation_portfolio_nav.png"))

# 6. Validation portfolio drawdowns
drawdown_matrix <- apply(as.matrix(portfolio_returns), 2, function(r) {
  w <- cumprod(1 + ifelse(is.finite(r), r, 0))
  w / cummax(w) - 1
})
dd_df <- data.frame(Date = zoo::index(portfolio_returns), drawdown_matrix, check.names = FALSE)
dd_long <- reshape(
  dd_df,
  varying = names(dd_df)[-1],
  v.names = "Drawdown",
  timevar = "Portfolio",
  times = names(dd_df)[-1],
  direction = "long"
)
p6 <- ggplot2::ggplot(dd_long, ggplot2::aes(Date, Drawdown, colour = Portfolio)) +
  ggplot2::geom_line(linewidth = 0.75) +
  ggplot2::scale_y_continuous(labels = scales::label_percent()) +
  ggplot2::labs(title = "Validation portfolio drawdown", x = NULL, y = NULL, colour = NULL) +
  theme_research()
save_plot(p6, file.path(main_dir, "06_validation_portfolio_drawdown.png"))

# =============================================================================
# APPENDIX FIGURES
# =============================================================================

# A1. Return correlation by candidate pair
a1 <- screening_results[order(screening_results$ReturnCorrelation), , drop = FALSE]
a1$pair_id <- factor(a1$pair_id, levels = a1$pair_id)
pA1 <- ggplot2::ggplot(a1, ggplot2::aes(pair_id, ReturnCorrelation, fill = economic_group)) +
  ggplot2::geom_col(show.legend = FALSE) + ggplot2::coord_flip() +
  ggplot2::labs(title = "Appendix A1. Formation return correlations", x = NULL, y = "Daily return correlation") + theme_research()
save_plot(pA1, file.path(appendix_dir, "A1_formation_return_correlations.png"), 8.5, 7)

# A2. Residual ADF statistic across all candidates
a2 <- screening_results[order(screening_results$ResidualADFStatistic), , drop = FALSE]
a2$pair_id <- factor(a2$pair_id, levels = a2$pair_id)
pA2 <- ggplot2::ggplot(a2, ggplot2::aes(pair_id, ResidualADFStatistic, fill = ResidualADFReject5Percent)) +
  ggplot2::geom_col(show.legend = FALSE) + ggplot2::geom_hline(yintercept = -2.86, linetype = "dashed") +
  ggplot2::coord_flip() +
  ggplot2::scale_fill_manual(values = c("TRUE" = "#166534", "FALSE" = "grey65")) +
  ggplot2::labs(title = "Appendix A2. Residual ADF diagnostics", x = NULL, y = "ADF statistic") + theme_research()
save_plot(pA2, file.path(appendix_dir, "A2_residual_adf.png"), 8.5, 7)

# A3. Phillips-Ouliaris Pu and Pz evidence
po_df <- rbind(
  data.frame(Pair = screening_results$pair_id, Test = "Pu", Statistic = screening_results$POStatistic, Reject = screening_results$POReject5Percent),
  data.frame(Pair = screening_results$pair_id, Test = "Pz", Statistic = screening_results$PzStatistic, Reject = screening_results$PzReject5Percent)
)
pA3 <- ggplot2::ggplot(po_df, ggplot2::aes(Statistic, reorder(Pair, Statistic), colour = Test, shape = Reject)) +
  ggplot2::geom_point(size = 2.4) +
  ggplot2::labs(title = "Appendix A3. Phillips-Ouliaris diagnostics", subtitle = "Pu and normalisation-invariant Pz statistics", x = "Test statistic", y = NULL, colour = "Test", shape = "Reject 5%") + theme_research()
save_plot(pA3, file.path(appendix_dir, "A3_phillips_ouliaris.png"), 9, 7)

# A4. Half-life distribution
pA4 <- ggplot2::ggplot(screening_results, ggplot2::aes(EstimatedHalfLifeDays)) +
  ggplot2::geom_histogram(bins = 14, fill = "#1F4E79", colour = "white") +
  ggplot2::geom_vline(xintercept = 126, linetype = "dashed", colour = "#B22222") +
  ggplot2::coord_cartesian(xlim = c(0, 800)) +
  ggplot2::labs(title = "Appendix A4. Estimated mean-reversion half-life", subtitle = "Dashed line marks the exploratory 126-day ceiling", x = "Trading days", y = "Candidate pairs") + theme_research()
save_plot(pA4, file.path(appendix_dir, "A4_half_life_distribution.png"))

# A5. Hedge-ratio stability
stability <- screening_results[order(screening_results$BetaCoefficientOfVariation), , drop = FALSE]
stability$pair_id <- factor(stability$pair_id, levels = stability$pair_id)
pA5 <- ggplot2::ggplot(stability, ggplot2::aes(pair_id, BetaCoefficientOfVariation, fill = pair_id %in% selected_pairs$pair_id)) +
  ggplot2::geom_col(show.legend = FALSE) + ggplot2::geom_hline(yintercept = 1, linetype = "dashed", colour = "#B22222") +
  ggplot2::coord_flip() +
  ggplot2::scale_fill_manual(values = c("TRUE" = "#166534", "FALSE" = "grey70")) +
  ggplot2::labs(title = "Appendix A5. Hedge-ratio stability", subtitle = "Lower coefficient of variation indicates greater stability", x = NULL, y = "Beta coefficient of variation") + theme_research()
save_plot(pA5, file.path(appendix_dir, "A5_beta_stability.png"), 8.5, 7)

# A6. Validation trade win rate
trade_summary <- trade_analysis$summary
pA6 <- ggplot2::ggplot(trade_summary, ggplot2::aes(reorder(Pair, WinRate), WinRate, fill = ProfitFactor > 1)) +
  ggplot2::geom_col(show.legend = FALSE) + ggplot2::coord_flip() +
  ggplot2::scale_y_continuous(labels = scales::label_percent()) +
  ggplot2::scale_fill_manual(values = c("TRUE" = "#166534", "FALSE" = "#B22222")) +
  ggplot2::labs(title = "Appendix A6. Trade win rate", subtitle = "Green denotes profit factor above one", x = NULL, y = "Win rate") + theme_research()
save_plot(pA6, file.path(appendix_dir, "A6_trade_win_rate.png"))

# A7. Profit factor
pA7 <- ggplot2::ggplot(trade_summary, ggplot2::aes(reorder(Pair, ProfitFactor), ProfitFactor, fill = ProfitFactor > 1)) +
  ggplot2::geom_col(show.legend = FALSE) + ggplot2::geom_hline(yintercept = 1, linetype = "dashed") +
  ggplot2::coord_flip() + ggplot2::scale_fill_manual(values = c("TRUE" = "#166534", "FALSE" = "#B22222")) +
  ggplot2::labs(title = "Appendix A7. Validation profit factor", x = NULL, y = "Profit factor") + theme_research()
save_plot(pA7, file.path(appendix_dir, "A7_profit_factor.png"))

# A8. Turnover / cost burden
pA8 <- ggplot2::ggplot(trade_summary, ggplot2::aes(reorder(Pair, TransactionCostSum), TransactionCostSum)) +
  ggplot2::geom_col(fill = "#7F1D1D") + ggplot2::coord_flip() +
  ggplot2::scale_y_continuous(labels = scales::label_percent()) +
  ggplot2::labs(title = "Appendix A8. Validation transaction-cost burden", x = NULL, y = "Cumulative modelled transaction cost") + theme_research()
save_plot(pA8, file.path(appendix_dir, "A8_transaction_costs.png"))

# A9. Time in market
pA9 <- ggplot2::ggplot(trade_summary, ggplot2::aes(reorder(Pair, TimeInMarket), TimeInMarket)) +
  ggplot2::geom_col(fill = "#1F4E79") + ggplot2::coord_flip() +
  ggplot2::scale_y_continuous(labels = scales::label_percent()) +
  ggplot2::labs(title = "Appendix A9. Validation time in market", x = NULL, y = "Proportion of validation days active") + theme_research()
save_plot(pA9, file.path(appendix_dir, "A9_time_in_market.png"))

# A10. Formation inverse-volatility weights
weights <- validation_portfolios$inverse_volatility$weights
pA10 <- ggplot2::ggplot(weights, ggplot2::aes(reorder(Pair, Weight), Weight)) +
  ggplot2::geom_col(fill = "#6A3D9A") + ggplot2::coord_flip() +
  ggplot2::scale_y_continuous(labels = scales::label_percent()) +
  ggplot2::labs(title = "Appendix A10. Formation inverse-volatility weights", x = NULL, y = "Portfolio weight") + theme_research()
save_plot(pA10, file.path(appendix_dir, "A10_inverse_volatility_weights.png"))

# A11. Pair-return correlation heatmap
corr <- validation_portfolios$pair_correlations
corr_long <- as.data.frame(as.table(corr))
names(corr_long) <- c("Pair1", "Pair2", "Correlation")
pA11 <- ggplot2::ggplot(corr_long, ggplot2::aes(Pair1, Pair2, fill = Correlation)) +
  ggplot2::geom_tile(colour = "white") +
  ggplot2::geom_text(ggplot2::aes(label = sprintf("%.2f", Correlation)), size = 3) +
  ggplot2::scale_fill_gradient2(low = "#B22222", mid = "white", high = "#166534", midpoint = 0, limits = c(-1, 1)) +
  ggplot2::labs(title = "Appendix A11. Validation pair-return correlations", x = NULL, y = NULL, fill = "Correlation") +
  theme_research() +
  ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
save_plot(pA11, file.path(appendix_dir, "A11_pair_correlation_heatmap.png"), 8.5, 7)

# A12. Average holding period
pA12 <- ggplot2::ggplot(trade_summary, ggplot2::aes(reorder(Pair, AverageHoldingDays), AverageHoldingDays)) +
  ggplot2::geom_col(fill = "#0F766E") + ggplot2::coord_flip() +
  ggplot2::labs(title = "Appendix A12. Average trade holding period", x = NULL, y = "Trading days") + theme_research()
save_plot(pA12, file.path(appendix_dir, "A12_average_holding_period.png"))

message("Research figures written to: ", figure_root)
