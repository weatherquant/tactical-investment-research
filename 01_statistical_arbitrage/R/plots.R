# =============================================================================
# RESEARCH GRAPHICS
# Adaptive Statistical Arbitrage
# =============================================================================


plot_research_outputs <- function(backtest,
                                  symbols,
                                  output_directory) {
  
  dir.create(
    output_directory,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  df <-
    data.frame(
      
      date =
        zoo::index(backtest),
      
      price_y =
        as.numeric(
          backtest[, "price_y"]
        ),
      
      price_x =
        as.numeric(
          backtest[, "price_x"]
        ),
      
      beta =
        as.numeric(
          backtest[, "beta"]
        ),
      
      spread =
        as.numeric(
          backtest[, "spread"]
        ),
      
      z =
        as.numeric(
          backtest[, "z"]
        ),
      
      position =
        as.numeric(
          backtest[, "position"]
        ),
      
      net_return =
        as.numeric(
          backtest[, "net_return"]
        )
    )
  
  # ---------------------------------------------------------------------------
  # NAV and drawdown
  # ---------------------------------------------------------------------------
  
  df$nav <-
    wealth_index(
      df$net_return
    )
  
  df$drawdown <-
    drawdown_series(
      df$net_return
    )
  
  # ===========================================================================
  # 1. Normalised asset prices
  # ===========================================================================
  
  normalised_y <-
    df$price_y /
    df$price_y[1] *
    100
  
  normalised_x <-
    df$price_x /
    df$price_x[1] *
    100
  
  price_df <-
    data.frame(
      
      date =
        rep(df$date, 2),
      
      asset =
        rep(
          symbols,
          each = nrow(df)
        ),
      
      value =
        c(
          normalised_y,
          normalised_x
        )
    )
  
  p_prices <-
    ggplot2::ggplot(
      price_df,
      ggplot2::aes(
        x = date,
        y = value,
        colour = asset
      )
    ) +
    
    ggplot2::geom_line(
      linewidth = 0.65
    ) +
    
    ggplot2::theme_minimal() +
    
    ggplot2::labs(
      title =
        "Normalised Adjusted Prices",
      subtitle =
        paste(symbols, collapse = " versus "),
      x = NULL,
      y = "Start = 100",
      colour = NULL
    )
  
  # ===========================================================================
  # 2. Spread z-score
  # ===========================================================================
  
  p_zscore <-
    ggplot2::ggplot(
      df,
      ggplot2::aes(
        x = date,
        y = z
      )
    ) +
    
    ggplot2::geom_hline(
      yintercept = 0,
      colour = "grey50"
    ) +
    
    ggplot2::geom_hline(
      yintercept = c(-2, 2),
      linetype = "dashed",
      colour = "#B22222"
    ) +
    
    ggplot2::geom_line(
      linewidth = 0.55,
      colour = "#1F4E79"
    ) +
    
    ggplot2::theme_minimal() +
    
    ggplot2::labs(
      title =
        "Standardised Relative-Value Spread",
      x = NULL,
      y = "z-score"
    )
  
  # ===========================================================================
  # 3. Hedge ratio
  # ===========================================================================
  
  p_beta <-
    ggplot2::ggplot(
      df,
      ggplot2::aes(
        x = date,
        y = beta
      )
    ) +
    
    ggplot2::geom_line(
      linewidth = 0.6,
      colour = "#6A3D9A"
    ) +
    
    ggplot2::theme_minimal() +
    
    ggplot2::labs(
      title =
        "Estimated Hedge Ratio",
      x = NULL,
      y = expression(beta[t])
    )
  
  # ===========================================================================
  # 4. Strategy NAV
  # ===========================================================================
  
  p_nav <-
    ggplot2::ggplot(
      df,
      ggplot2::aes(
        x = date,
        y = nav
      )
    ) +
    
    ggplot2::geom_line(
      linewidth = 0.75,
      colour = "#166534"
    ) +
    
    ggplot2::theme_minimal() +
    
    ggplot2::labs(
      title =
        "Net Strategy NAV",
      subtitle =
        "After stated transaction costs",
      x = NULL,
      y = "Growth of $1"
    )
  
  # ===========================================================================
  # 5. Drawdown
  # ===========================================================================
  
  p_drawdown <-
    ggplot2::ggplot(
      df,
      ggplot2::aes(
        x = date,
        y = drawdown
      )
    ) +
    
    ggplot2::geom_area(
      fill = "#B22222",
      alpha = 0.65
    ) +
    
    ggplot2::scale_y_continuous(
      labels =
        scales::label_percent()
    ) +
    
    ggplot2::theme_minimal() +
    
    ggplot2::labs(
      title =
        "Strategy Drawdown",
      x = NULL,
      y = NULL
    )
  
  # ---------------------------------------------------------------------------
  # Save
  # ---------------------------------------------------------------------------
  
  plots <-
    list(
      prices = p_prices,
      zscore = p_zscore,
      hedge_ratio = p_beta,
      nav = p_nav,
      drawdown = p_drawdown
    )
  
  for (plot_name in names(plots)) {
    
    ggplot2::ggsave(
      
      filename =
        file.path(
          output_directory,
          paste0(
            plot_name,
            ".png"
          )
        ),
      
      plot =
        plots[[plot_name]],
      
      width = 9,
      
      height = 4.8,
      
      dpi = 180
    )
  }
  
  invisible(plots)
}