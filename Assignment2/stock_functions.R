# =============================================================================
# BDA400 - Assignment 2: Technical Analysis using R (Preliminary Stage)
# Author : Keyur Amin
# File   : stock_functions.R
# Purpose: Utility functions to
#            1. read the portfolio file,
#            2. import stock data for every symbol with quantmod, and
#            3. compute basic statistics (moving averages, mean, mode,
#               median, standard deviation) for each stock.
# =============================================================================

suppressPackageStartupMessages({
  library(quantmod)
  library(TTR)
  library(xts)
})

# -----------------------------------------------------------------------------
# read_portfolio()
# Reads the portfolio text file (one ticker symbol per line), removes blank
# lines, comments (#) and surrounding spaces, and returns a character vector.
# -----------------------------------------------------------------------------
read_portfolio <- function(file = "portfolio.txt") {
  if (!file.exists(file)) {
    stop("Portfolio file not found: ", file)
  }
  symbols <- trimws(readLines(file, warn = FALSE))
  symbols <- symbols[symbols != "" & !startsWith(symbols, "#")]
  symbols <- unique(toupper(symbols))
  if (length(symbols) == 0) stop("No stock symbols found in ", file)
  symbols
}

# -----------------------------------------------------------------------------
# xts_to_df()
# Converts the xts object returned by quantmod into a regular data frame with
# a Date column and clean column names (Open, High, Low, Close, Volume,
# Adjusted). quantmod names the columns e.g. "AAPL.Open" or "TD.TO.Open", so
# we keep only the text after the last dot.
# -----------------------------------------------------------------------------
xts_to_df <- function(x) {
  df <- data.frame(Date = as.Date(index(x)), coredata(x), row.names = NULL)
  names(df)[-1] <- sub(".*\\.", "", names(df)[-1])
  df
}

# -----------------------------------------------------------------------------
# load_stock_data()
# Reads portfolio.txt and downloads daily price data from Yahoo Finance for
# each symbol using quantmod::getSymbols().
#   * Each stock is stored as its own data frame in the global environment
#     (e.g. AAPL, MSFT, TD.TO), as the assignment asks.
#   * A named list of all the data frames is also returned so the other
#     functions can loop over the portfolio easily.
# A failed download for one symbol does not stop the others.
# -----------------------------------------------------------------------------
load_stock_data <- function(portfolio_file = "portfolio.txt",
                            from = Sys.Date() - 365,
                            to   = Sys.Date(),
                            assign_global = TRUE) {
  symbols    <- read_portfolio(portfolio_file)
  stock_list <- list()

  for (sym in symbols) {
    cat(sprintf("Downloading %-8s ... ", sym))
    result <- tryCatch({
      x <- getSymbols(sym, src = "yahoo", from = from, to = to,
                      auto.assign = FALSE)
      x <- na.omit(x)
      xts_to_df(x)
    }, error = function(e) {
      cat("FAILED (", conditionMessage(e), ")\n", sep = "")
      NULL
    })

    if (!is.null(result)) {
      stock_list[[sym]] <- result
      if (assign_global) assign(sym, result, envir = .GlobalEnv)
      cat(sprintf("OK  (%d rows, %s to %s)\n", nrow(result),
                  min(result$Date), max(result$Date)))
    }
  }

  cat(sprintf("\nLoaded %d of %d symbols.\n", length(stock_list), length(symbols)))
  invisible(stock_list)
}

# -----------------------------------------------------------------------------
# stat_mode()
# Base R has no function for the statistical mode. Stock prices are
# continuous, so values are rounded (2 decimals = cents by default) before
# counting. If several values tie, the first (lowest) one is returned.
# -----------------------------------------------------------------------------
stat_mode <- function(x, digits = 2) {
  x <- round(x[!is.na(x)], digits)
  if (length(x) == 0) return(NA_real_)
  counts <- table(x)
  as.numeric(names(counts)[which.max(counts)])
}

# -----------------------------------------------------------------------------
# add_moving_averages()
# Adds moving-average columns to a stock data frame using the TTR package:
#   SMA_20, SMA_50 : simple moving averages of the closing price
#   EMA_20         : exponential moving average of the closing price
# The first n-1 rows of each average are NA (not enough history yet).
# -----------------------------------------------------------------------------
add_moving_averages <- function(df, sma_short = 20, sma_long = 50, ema_n = 20) {
  n <- nrow(df)
  df$SMA_20 <- if (n >= sma_short) as.numeric(SMA(df$Close, n = sma_short)) else NA
  df$SMA_50 <- if (n >= sma_long)  as.numeric(SMA(df$Close, n = sma_long))  else NA
  df$EMA_20 <- if (n >= ema_n)     as.numeric(EMA(df$Close, n = ema_n))     else NA
  df$Daily_Return <- c(NA, diff(df$Close) / head(df$Close, -1))
  df
}

# -----------------------------------------------------------------------------
# calculate_statistics()
# Takes ONE stock's data frame and returns a one-row data frame with:
#   mean, median, mode, standard deviation, min and max of the closing price,
#   the latest 20-day SMA, 50-day SMA and 20-day EMA,
#   average daily volume, and mean / SD of daily returns.
# -----------------------------------------------------------------------------
calculate_statistics <- function(df, symbol = "") {
  if (!"SMA_20" %in% names(df)) df <- add_moving_averages(df)
  close <- df$Close
  last  <- nrow(df)

  data.frame(
    Symbol        = symbol,
    Start_Date    = min(df$Date),
    End_Date      = max(df$Date),
    Trading_Days  = last,
    Last_Close    = round(close[last], 2),
    Mean_Close    = round(mean(close, na.rm = TRUE), 2),
    Median_Close  = round(median(close, na.rm = TRUE), 2),
    Mode_Close    = stat_mode(close),
    SD_Close      = round(sd(close, na.rm = TRUE), 2),
    Min_Close     = round(min(close, na.rm = TRUE), 2),
    Max_Close     = round(max(close, na.rm = TRUE), 2),
    SMA_20        = round(df$SMA_20[last], 2),
    SMA_50        = round(df$SMA_50[last], 2),
    EMA_20        = round(df$EMA_20[last], 2),
    Avg_Volume    = round(mean(df$Volume, na.rm = TRUE)),
    Mean_Return_Pct = round(100 * mean(df$Daily_Return, na.rm = TRUE), 3),
    SD_Return_Pct   = round(100 * sd(df$Daily_Return, na.rm = TRUE), 3),
    stringsAsFactors = FALSE,
    row.names = NULL
  )
}

# -----------------------------------------------------------------------------
# calculate_portfolio_statistics()
# Runs calculate_statistics() on every stock in the list and stacks the
# results into a single summary data frame (one row per stock).
# -----------------------------------------------------------------------------
calculate_portfolio_statistics <- function(stock_list) {
  rows <- lapply(names(stock_list), function(sym) {
    calculate_statistics(stock_list[[sym]], sym)
  })
  do.call(rbind, rows)
}
