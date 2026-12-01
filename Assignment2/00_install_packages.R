# =============================================================================
# BDA400 - Assignment 2: Technical Analysis using R (Preliminary Stage)
# Author : Keyur Amin
# File   : 00_install_packages.R
# Purpose: Install and load every R package needed for the technical analysis
#          project. Run this ONCE before running main.R.
# =============================================================================

# Make the folder containing this script the working directory, so the
# relative paths below work when the file is run with RStudio's Source button.
script_dir <- tryCatch(dirname(sys.frame(1)$ofile), error = function(e) NULL)
if (!is.null(script_dir)) setwd(script_dir)
cat("Working directory:", getwd(), "\n")

required_packages <- c(
  "quantmod",  # downloads stock prices from Yahoo Finance; charting
  "TTR",       # Technical Trading Rules: SMA, EMA, RSI, Bollinger Bands, ...
  "xts",       # extensible time series (format returned by quantmod)
  "zoo",       # ordered observations / rolling functions (used by xts)
  "knitr",     # kable() for nicely formatted tables
  "ggplot2"    # visualisations
)

# Install only the packages that are not already installed
missing_packages <- required_packages[
  !(required_packages %in% rownames(installed.packages()))
]

if (length(missing_packages) > 0) {
  cat("Installing:", paste(missing_packages, collapse = ", "), "\n")
  repo <- unname(getOption("repos")["CRAN"])
  if (is.na(repo) || repo == "@CRAN@") repo <- "https://cloud.r-project.org"
  install.packages(missing_packages, repos = repo)
} else {
  cat("All required packages are already installed.\n")
}

# Load the packages and confirm that each one works
for (pkg in required_packages) {
  suppressPackageStartupMessages(library(pkg, character.only = TRUE))
  cat(sprintf("%-10s version %s loaded\n", pkg, as.character(packageVersion(pkg))))
}
