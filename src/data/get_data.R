# get_data.R
# Fetch historical cryptocurrency data and compute log-returns for FTX crash analysis
#
# Data Sources (all from Yahoo Finance via quantmod):
#   - BTC-USD: Bitcoin (Market Beta / "S&P 500" of crypto)
#   - ETH-USD: Ethereum (DeFi Infrastructure / "Nasdaq" of crypto)
#   - BNB-USD: Binance Coin (Rival Exchange)
#   - SOL-USD: Solana (Systemic Risk Vector - heavily tied to FTX/Alameda)
#
# Key Events in Analysis Window:
#   - 2021-11-10: Bitcoin ATH (~$69k), market peak
#   - 2022-05-09: Terra/Luna collapse begins
#   - 2022-11-02: CoinDesk exposes Alameda balance sheet
#   - 2022-11-08: FTX halts withdrawals
#   - 2022-11-11: FTX files for bankruptcy
#
# Outputs:
#   - data/raw/{btc,eth,bnb,sol}_raw.csv (original prices)
#   - data/processed/ftx_crypto_log_returns.csv (aligned log-returns)
#
# Usage: source("src/data/get_data.R")

# ------------------------------------------------------------------------------
# SETUP
# ------------------------------------------------------------------------------

# Ensure we're running from project root
if (!file.exists("README.md")) {
    stop("Please run this script from the project root directory")
}

# Load required libraries
suppressPackageStartupMessages({
    library(quantmod)
    library(dplyr)
    library(readr)
    library(xts)
    library(zoo)
})

# Configure logging
log_info <- function(...) message(sprintf("[%s] %s", Sys.time(), sprintf(...)))
log_warn <- function(...) warning(sprintf("[%s] %s", Sys.time(), sprintf(...)), call. = FALSE)
log_error <- function(...) stop(sprintf("[%s] %s", Sys.time(), sprintf(...)), call. = FALSE)

# ------------------------------------------------------------------------------
# CONFIGURATION
# ------------------------------------------------------------------------------

# Analysis period: Capture bull run peak, Terra/Luna crash, and FTX collapse
ANALYSIS_START <- as.Date("2021-01-01")
ANALYSIS_END   <- as.Date("2023-01-01")

# Data sources: Yahoo Finance crypto tickers
DATA_SOURCES <- list(
    BTC = list(
        name = "Bitcoin",
        symbol = "BTC-USD",
        role = "Market Beta (S&P 500 of crypto)"
    ),
    ETH = list(
        name = "Ethereum",
        symbol = "ETH-USD",
        role = "DeFi Infrastructure (Nasdaq of crypto)"
    ),
    BNB = list(
        name = "Binance Coin",
        symbol = "BNB-USD",
        role = "Rival Exchange"
    ),
    SOL = list(
        name = "Solana",
        symbol = "SOL-USD",
        role = "Systemic Risk Vector (FTX/Alameda exposure)"
    )
)

# Output paths
OUTPUT_DIR  <- "data/processed"
RAW_DIR     <- "data/raw"
OUTPUT_FILE <- file.path(OUTPUT_DIR, "ftx_crypto_log_returns.csv")

# ------------------------------------------------------------------------------
# FUNCTIONS
# ------------------------------------------------------------------------------

#' Download historical crypto data from Yahoo Finance
#'
#' @param symbol Character. Yahoo Finance symbol (e.g., "BTC-USD")
#' @param start_date Date. Start date for data
#' @param end_date Date. End date for data
#' @return data.frame with date and close columns, or NULL on failure
download_yahoo <- function(symbol, start_date, end_date) {
    log_info("  Downloading %s from Yahoo Finance...", symbol)
    
    tryCatch({
        # Create isolated environment for getSymbols
        data_env <- new.env()
        
        # Download data (suppressing quantmod messages)
        suppressWarnings({
            getSymbols(
                symbol,
                src = "yahoo",
                from = start_date,
                to = end_date,
                env = data_env,
                auto.assign = TRUE
            )
        })
        
        # Extract the xts object
        xts_data <- get(symbol, envir = data_env)
        
        if (is.null(xts_data) || nrow(xts_data) == 0) {
            log_warn("  No data returned for %s", symbol)
            return(NULL)
        }
        
        # Use Adjusted close (accounts for splits, safer for crypto)
        adj_col <- paste0(symbol, ".Adjusted")
        
        if (!adj_col %in% colnames(xts_data)) {
            # Fallback to Close if Adjusted not available
            adj_col <- paste0(symbol, ".Close")
        }
        
        # Convert to data.frame
        result <- data.frame(
            date = index(xts_data),
            close = as.numeric(xts_data[, adj_col])
        )
        
        # Remove any NA values
        result <- result[!is.na(result$close), ]
        result <- result[order(result$date), ]
        
        log_info("  Retrieved %d observations (%s to %s)", 
                 nrow(result), min(result$date), max(result$date))
        
        return(result)
        
    }, error = function(e) {
        log_warn("  Download failed for %s: %s", symbol, e$message)
        return(NULL)
    })
}

#' Compute daily log-returns from price series
#'
#' @param prices Numeric vector of prices
#' @return Numeric vector of log-returns (length = length(prices) - 1)
compute_log_returns <- function(prices) {
    log(prices[-1] / prices[-length(prices)])
}

#' Align multiple data frames to common dates with forward-fill for gaps
#'
#' @param df_list Named list of data frames, each with 'date' and 'close' columns
#' @return data.frame with aligned dates and prices for all assets
align_series <- function(df_list) {
    # Convert each to xts for easier merging
    xts_list <- lapply(names(df_list), function(name) {
        df <- df_list[[name]]
        xts_obj <- xts(df$close, order.by = df$date)
        colnames(xts_obj) <- name
        return(xts_obj)
    })
    
    # Merge all series (outer join to keep all dates)
    merged <- do.call(merge, xts_list)
    
    # Forward-fill small gaps (common in crypto APIs)
    merged <- na.locf(merged, na.rm = FALSE)
    
    # Remove any remaining NAs (leading NAs from locf)
    merged <- na.omit(merged)
    
    # Convert back to data.frame
    result <- data.frame(
        date = index(merged),
        as.data.frame(merged)
    )
    
    return(result)
}

# ------------------------------------------------------------------------------
# MAIN PIPELINE
# ------------------------------------------------------------------------------

main <- function() {
    log_info("=== Starting FTX Crypto Data Ingestion Pipeline ===")
    log_info("Analysis period: %s to %s", ANALYSIS_START, ANALYSIS_END)
    log_info("Data sources: %d cryptocurrencies from Yahoo Finance", length(DATA_SOURCES))
    
    # Ensure directories exist
    if (!dir.exists(OUTPUT_DIR)) dir.create(OUTPUT_DIR, recursive = TRUE)
    if (!dir.exists(RAW_DIR)) dir.create(RAW_DIR, recursive = TRUE)
    
    # -------------------------------------------------------------------------
    # Step 1: Download all crypto data
    # -------------------------------------------------------------------------
    log_info("Step 1: Downloading cryptocurrency data from Yahoo Finance")
    
    raw_data <- list()
    
    for (code in names(DATA_SOURCES)) {
        info <- DATA_SOURCES[[code]]
        log_info("Fetching %s (%s)...", info$name, info$symbol)
        
        data <- download_yahoo(info$symbol, ANALYSIS_START, ANALYSIS_END)
        
        if (is.null(data) || nrow(data) == 0) {
            log_error("Failed to download %s - aborting", code)
        }
        
        # Save raw data
        raw_file <- file.path(RAW_DIR, sprintf("%s_raw.csv", tolower(code)))
        write_csv(data, raw_file)
        log_info("  Saved to %s", raw_file)
        
        raw_data[[code]] <- data
    }
    
    # -------------------------------------------------------------------------
    # Step 2: Align all series to common trading days
    # -------------------------------------------------------------------------
    log_info("Step 2: Aligning series to common dates (with forward-fill for gaps)")
    
    aligned_prices <- align_series(raw_data)
    
    log_info("Aligned data: %d common trading days", nrow(aligned_prices))
    log_info("Date range: %s to %s", 
             min(aligned_prices$date), max(aligned_prices$date))
    
    if (nrow(aligned_prices) < 100) {
        log_error("Insufficient aligned data points: %d (need >= 100)", 
                  nrow(aligned_prices))
    }
    
    # -------------------------------------------------------------------------
    # Step 3: Compute log-returns for all assets
    # -------------------------------------------------------------------------
    log_info("Step 3: Computing daily log-returns")
    
    # Extract price columns (excluding date)
    price_cols <- setdiff(names(aligned_prices), "date")
    
    # Compute log-returns for each series
    returns_list <- lapply(price_cols, function(col) {
        compute_log_returns(aligned_prices[[col]])
    })
    names(returns_list) <- price_cols
    
    # Create output dataframe
    output_df <- data.frame(
        date = aligned_prices$date[-1],  # Drop first date (no return)
        BTC = returns_list$BTC,
        ETH = returns_list$ETH,
        BNB = returns_list$BNB,
        SOL = returns_list$SOL
    )
    
    log_info("Log-returns computed: %d observations", nrow(output_df))
    
    # -------------------------------------------------------------------------
    # Step 4: Save processed data
    # -------------------------------------------------------------------------
    log_info("Step 4: Saving processed data to %s", OUTPUT_FILE)
    
    write_csv(output_df, OUTPUT_FILE)
    
    log_info("Output saved: %d rows, %d columns", nrow(output_df), ncol(output_df))
    
    # -------------------------------------------------------------------------
    # Step 5: Data quality report
    # -------------------------------------------------------------------------
    log_info("=== Data Quality Report ===")
    
    # Summary statistics
    log_info("Summary Statistics (Log Returns):")
    for (col in c("BTC", "ETH", "BNB", "SOL")) {
        vals <- output_df[[col]]
        log_info("  %s: mean=%.6f, sd=%.6f, min=%.4f, max=%.4f",
                 col, mean(vals), sd(vals), min(vals), max(vals))
    }
    
    # Correlation matrix
    log_info("Correlation Matrix:")
    cor_matrix <- cor(output_df[, c("BTC", "ETH", "BNB", "SOL")])
    log_info("  BTC-ETH: %.4f", cor_matrix["BTC", "ETH"])
    log_info("  BTC-BNB: %.4f", cor_matrix["BTC", "BNB"])
    log_info("  BTC-SOL: %.4f", cor_matrix["BTC", "SOL"])
    log_info("  ETH-SOL: %.4f", cor_matrix["ETH", "SOL"])
    log_info("  BNB-SOL: %.4f", cor_matrix["BNB", "SOL"])
    
    # Key event dates in FTX saga
    log_info("Key Event Dates:")
    event_dates <- c(
        "2021-11-10" = "Bitcoin ATH (~$69k)",
        "2022-05-09" = "Terra/Luna collapse begins",
        "2022-06-13" = "Celsius halts withdrawals",
        "2022-11-02" = "CoinDesk Alameda exposé",
        "2022-11-06" = "CZ announces FTT sell-off",
        "2022-11-08" = "FTX halts withdrawals",
        "2022-11-11" = "FTX bankruptcy filing"
    )
    
    for (d in names(event_dates)) {
        d_date <- as.Date(d)
        if (d_date %in% output_df$date) {
            row <- output_df[output_df$date == d_date, ]
            log_info("  %s (%s):", d, event_dates[d])
            log_info("    BTC=%.2f%%, ETH=%.2f%%, BNB=%.2f%%, SOL=%.2f%%",
                     row$BTC * 100, row$ETH * 100, row$BNB * 100, row$SOL * 100)
        }
    }
    
    # Data sources attribution
    log_info("=== Data Sources ===")
    for (code in names(DATA_SOURCES)) {
        info <- DATA_SOURCES[[code]]
        log_info("  %s: %s - %s", code, info$name, info$role)
    }
    
    log_info("=== Data Ingestion Complete ===")
    
    invisible(output_df)
}

# ------------------------------------------------------------------------------
# EXECUTION
# ------------------------------------------------------------------------------

result <- main()

# Print confirmation
message("\n", paste(rep("=", 70), collapse = ""))
message("✓ Log-returns saved to: ", OUTPUT_FILE)
message("  Observations: ", nrow(result))
message("  Date range: ", min(result$date), " to ", max(result$date))
message("  Columns: date, BTC, ETH, BNB, SOL")
message("\n  Data Sources (Yahoo Finance):")
message("  • BTC  - Bitcoin (Market Beta)")
message("  • ETH  - Ethereum (DeFi Infrastructure)")
message("  • BNB  - Binance Coin (Rival Exchange)")
message("  • SOL  - Solana (Systemic Risk Vector)")
message("\n  Key Analysis Targets:")
message("  • 2022-05: Terra/Luna collapse (precursor)")
message("  • 2022-11: FTX collapse (primary event)")
message(paste(rep("=", 70), collapse = ""))
