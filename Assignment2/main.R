# =============================================================================
# BDA400 - Assignment 2: Technical Analysis using R (Preliminary Stage)
# Author : Keyur Amin
# File   : main.R
# Purpose: Runs the whole preliminary-stage workflow:
#            load portfolio -> download data -> add moving averages ->
#            compute statistics -> display tables -> draw charts.
# How to run: open the Assignment2 folder in RStudio
#             (Session > Set Working Directory > To Source File Location)
#             and click "Source".
# =============================================================================

# Make the folder containing this script the working directory, so the
# relative paths below work when the file is run with RStudio's Source button.
script_dir <- tryCatch(dirname(sys.frame(1)$ofile), error = function(e) NULL)
if (!is.null(script_dir)) setwd(script_dir)
cat("Working directory:", getwd(), "\n")

source("stock_functions.R")
source("display_utils.R")

# ---- 1. Configuration --------------------------------------------------------
PORTFOLIO_FILE <- "portfolio.txt"
START_DATE     <- Sys.Date() - 365      # one year of daily data
END_DATE       <- Sys.Date()
OUTPUT_DIR     <- "output"
dir.create(OUTPUT_DIR, showWarnings = FALSE)

cat("Portfolio symbols:", paste(read_portfolio(PORTFOLIO_FILE), collapse = ", "), "\n\n")

# ---- 2. Import the stock data ------------------------------------------------
# Creates one data frame per symbol in the global environment (AAPL, MSFT, ...)
stocks <- load_stock_data(PORTFOLIO_FILE, from = START_DATE, to = END_DATE)

# ---- 3. Add moving averages to every data frame -------------------------------
stocks <- lapply(stocks, add_moving_averages)
for (sym in names(stocks)) assign(sym, stocks[[sym]], envir = .GlobalEnv)

# ---- 4. Compute statistics ----------------------------------------------------
# Example for a single stock:
first_sym   <- names(stocks)[1]
single_stats <- calculate_statistics(stocks[[first_sym]], first_sym)
print(t(single_stats))

# All stocks in one structured data frame:
portfolio_stats <- calculate_portfolio_statistics(stocks)
write.csv(portfolio_stats, file.path(OUTPUT_DIR, "portfolio_statistics.csv"),
          row.names = FALSE)

# ---- 5. Display the data ------------------------------------------------------
for (sym in names(stocks)) {
  display_quote_summary(stocks[[sym]], sym)
  display_stock_table(stocks[[sym]], sym, n = 5)
}
display_statistics(portfolio_stats)

# Interactive spreadsheet-style view in RStudio (uncomment to use):
# View(AAPL)
# View(portfolio_stats)

# ---- 6. Visualisations ----------------------------------------------------------
for (sym in names(stocks)) {
  # Candlestick chart (shown in the RStudio Plots pane)
  plot_candlestick(stocks[[sym]], sym)

  # Price + moving averages (shown and saved as PNG)
  p <- plot_price_ma(stocks[[sym]], sym)
  print(p)
  ggsave(file.path(OUTPUT_DIR, paste0(make.names(sym), "_price_ma.png")),
         p, width = 9, height = 5, dpi = 120)
}

p_perf <- plot_portfolio_performance(stocks)
print(p_perf)
ggsave(file.path(OUTPUT_DIR, "portfolio_performance.png"), p_perf,
       width = 9, height = 5, dpi = 120)

p_box <- plot_return_boxplot(stocks)
print(p_box)
ggsave(file.path(OUTPUT_DIR, "daily_returns_boxplot.png"), p_box,
       width = 9, height = 5, dpi = 120)

cat("\nDone. Statistics and charts saved in the '", OUTPUT_DIR, "' folder.\n", sep = "")
