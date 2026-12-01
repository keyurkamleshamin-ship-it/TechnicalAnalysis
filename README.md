# TechnicalAnalysis

Repository: https://github.com/keyurkamleshamin-ship-it/TechnicalAnalysis

Course repository for **BDA400 – Data Science Tools and Techniques**
Author: **Keyur Amin**

A three-stage project that builds a stock technical-analysis tool in R.
Each assignment has its own folder.

| Folder | Assignment |
|---|---|
| `Assignment2/` | Technical Analysis using R – Preliminary Stage |

## Assignment 2 – Preliminary Stage

| File | Purpose |
|---|---|
| `portfolio.txt` | Stock symbols in the portfolio, one per line |
| `00_install_packages.R` | Installs and loads quantmod, TTR, xts, zoo, knitr, ggplot2 |
| `stock_functions.R` | `read_portfolio()`, `load_stock_data()`, `add_moving_averages()`, `stat_mode()`, `calculate_statistics()`, `calculate_portfolio_statistics()` |
| `display_utils.R` | Table, quote-summary and chart functions |
| `main.R` | Runs the full workflow and saves results to `output/` |
| `KeyurAmin_BDA400_A02.docx` | Assignment report with screenshots |

### How to run

1. Open RStudio and set the working directory to `Assignment2/`.
2. Run `source("00_install_packages.R")` once.
3. Run `source("main.R")`.

Data is downloaded from Yahoo Finance via `quantmod::getSymbols()`, so an internet connection is required.
