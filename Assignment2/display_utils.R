# =============================================================================
# BDA400 - Assignment 2: Technical Analysis using R (Preliminary Stage)
# Author : Keyur Amin
# File   : display_utils.R
# Purpose: Custom functions that display the imported stock data and the
#          calculated statistics in several ways:
#            1. Raw table view (first / last rows)
#            2. Yahoo Finance-style "quote summary"
#            3. Portfolio statistics table
#            4. Candlestick chart with moving averages and volume (quantmod)
#            5. Closing price + moving averages line chart (ggplot2)
#            6. Normalised performance comparison across the portfolio
#            7. Box plot of daily returns (risk comparison)
# =============================================================================

suppressPackageStartupMessages({
  library(quantmod)
  library(ggplot2)
  library(knitr)
})

# Formats large numbers like Yahoo Finance does (e.g. 52.3M, 1.2B)
format_big <- function(x) {
  ifelse(x >= 1e9, sprintf("%.2fB", x / 1e9),
  ifelse(x >= 1e6, sprintf("%.2fM", x / 1e6),
  ifelse(x >= 1e3, sprintf("%.2fK", x / 1e3), format(x))))
}

# -----------------------------------------------------------------------------
# 1. display_stock_table(): first and last n rows of one stock's data frame
# -----------------------------------------------------------------------------
display_stock_table <- function(df, symbol, n = 5) {
  cols <- intersect(c("Date", "Open", "High", "Low", "Close", "Adjusted",
                      "Volume", "SMA_20", "SMA_50", "EMA_20"), names(df))
  cat("\n=====================================================\n")
  cat(sprintf(" %s : %d rows x %d columns\n", symbol, nrow(df), ncol(df)))
  cat("=====================================================\n")
  cat("First", n, "rows:\n")
  print(kable(head(df[, cols], n), digits = 2, row.names = FALSE))
  cat("\nLast", n, "rows:\n")
  print(kable(tail(df[, cols], n), digits = 2, row.names = FALSE))
  invisible(df)
}

# -----------------------------------------------------------------------------
# 2. display_quote_summary(): Yahoo Finance-style summary panel for one stock
# -----------------------------------------------------------------------------
display_quote_summary <- function(df, symbol) {
  last  <- nrow(df)
  today <- df[last, ]
  prev  <- if (last > 1) df$Close[last - 1] else NA
  change     <- today$Close - prev
  change_pct <- 100 * change / prev
  year_df    <- df[df$Date > (max(df$Date) - 365), ]

  cat("\n-----------------------------------------------------\n")
  cat(sprintf(" %s   %.2f   %+.2f (%+.2f%%)   as of %s\n",
              symbol, today$Close, change, change_pct, format(today$Date)))
  cat("-----------------------------------------------------\n")
  summary_tbl <- data.frame(
    Field = c("Previous Close", "Open", "Day's Range", "52-Week Range",
              "Volume", "Avg. Volume", "20-Day SMA", "50-Day SMA"),
    Value = c(sprintf("%.2f", prev),
              sprintf("%.2f", today$Open),
              sprintf("%.2f - %.2f", today$Low, today$High),
              sprintf("%.2f - %.2f", min(year_df$Low), max(year_df$High)),
              format_big(today$Volume),
              format_big(round(mean(df$Volume, na.rm = TRUE))),
              sprintf("%.2f", today$SMA_20),
              sprintf("%.2f", today$SMA_50))
  )
  print(kable(summary_tbl, col.names = c("", "")))
  invisible(summary_tbl)
}

# -----------------------------------------------------------------------------
# 3. display_statistics(): the portfolio-wide statistics table
# -----------------------------------------------------------------------------
display_statistics <- function(stats_df) {
  cat("\n================ PORTFOLIO STATISTICS (Closing Price) ================\n")
  print(kable(stats_df[, c("Symbol", "Last_Close", "Mean_Close", "Median_Close",
                           "Mode_Close", "SD_Close", "Min_Close", "Max_Close")],
              digits = 2, row.names = FALSE))
  cat("\n================ MOVING AVERAGES, VOLUME & RETURNS ===================\n")
  print(kable(stats_df[, c("Symbol", "SMA_20", "SMA_50", "EMA_20",
                           "Avg_Volume", "Mean_Return_Pct", "SD_Return_Pct")],
              digits = 3, row.names = FALSE, format.args = list(big.mark = ",")))
  invisible(stats_df)
}

# -----------------------------------------------------------------------------
# 4. plot_candlestick(): quantmod candlestick chart + SMA 20/50 + volume
# -----------------------------------------------------------------------------
plot_candlestick <- function(df, symbol) {
  x <- xts(df[, c("Open", "High", "Low", "Close", "Volume")], order.by = df$Date)
  chartSeries(x, name = paste(symbol, "- Daily Candlestick"),
              type = "candlesticks", theme = chartTheme("white"),
              TA = "addVo(); addSMA(n = 20, col = 'blue'); addSMA(n = 50, col = 'red')")
}

# -----------------------------------------------------------------------------
# 5. plot_price_ma(): ggplot2 line chart of Close with SMA 20, SMA 50, EMA 20
# -----------------------------------------------------------------------------
plot_price_ma <- function(df, symbol) {
  long <- rbind(
    data.frame(Date = df$Date, Value = df$Close,  Series = "Close"),
    data.frame(Date = df$Date, Value = df$SMA_20, Series = "SMA 20"),
    data.frame(Date = df$Date, Value = df$SMA_50, Series = "SMA 50"),
    data.frame(Date = df$Date, Value = df$EMA_20, Series = "EMA 20")
  )
  long <- long[!is.na(long$Value), ]
  ggplot(long, aes(Date, Value, colour = Series)) +
    geom_line(linewidth = 0.7) +
    scale_colour_manual(values = c("Close" = "grey30", "SMA 20" = "#1f77b4",
                                   "SMA 50" = "#d62728", "EMA 20" = "#2ca02c")) +
    labs(title = paste(symbol, "- Closing Price and Moving Averages"),
         x = NULL, y = "Price", colour = NULL) +
    theme_minimal() +
    theme(legend.position = "top")
}

# -----------------------------------------------------------------------------
# 6. plot_portfolio_performance(): every stock rebased to 100 on day one,
#    so stocks with very different prices can be compared on one chart.
# -----------------------------------------------------------------------------
plot_portfolio_performance <- function(stock_list) {
  long <- do.call(rbind, lapply(names(stock_list), function(sym) {
    df <- stock_list[[sym]]
    data.frame(Date = df$Date, Index = 100 * df$Close / df$Close[1], Symbol = sym)
  }))
  ggplot(long, aes(Date, Index, colour = Symbol)) +
    geom_line(linewidth = 0.7) +
    geom_hline(yintercept = 100, linetype = "dashed", colour = "grey50") +
    labs(title = "Portfolio Performance (rebased to 100)",
         x = NULL, y = "Growth of 100", colour = NULL) +
    theme_minimal()
}

# -----------------------------------------------------------------------------
# 7. plot_return_boxplot(): distribution of daily returns for each stock
# -----------------------------------------------------------------------------
plot_return_boxplot <- function(stock_list) {
  long <- do.call(rbind, lapply(names(stock_list), function(sym) {
    df <- stock_list[[sym]]
    data.frame(Symbol = sym, Return = 100 * df$Daily_Return)
  }))
  long <- long[!is.na(long$Return), ]
  ggplot(long, aes(Symbol, Return, fill = Symbol)) +
    geom_boxplot(show.legend = FALSE, outlier.alpha = 0.4) +
    labs(title = "Distribution of Daily Returns", x = NULL, y = "Daily return (%)") +
    theme_minimal()
}
