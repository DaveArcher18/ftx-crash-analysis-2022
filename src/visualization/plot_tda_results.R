# plot_tda_results.R
# Create clean, publication-quality figures for the TDA analysis
#
# Produces two focused figures:
#   1. Rolling variance time series with key events marked
#   2. Pre-crash trend comparison (Terra vs FTX)
#
# Usage: source("src/visualization/plot_tda_results.R")

# ------------------------------------------------------------------------------
# SETUP
# ------------------------------------------------------------------------------

if (!file.exists("README.md")) {
    stop("Please run this script from the project root directory")
}

suppressPackageStartupMessages({
    library(dplyr)
    library(readr)
    library(ggplot2)
    library(patchwork)
})

log_info <- function(...) message(sprintf("[%s] %s", Sys.time(), sprintf(...)))

# ------------------------------------------------------------------------------
# CONFIGURATION
# ------------------------------------------------------------------------------

INPUT_FILE <- "data/processed/spectral_indicators.csv"
OUTPUT_DIR <- "reports/figures"

# Key dates
TERRA_DATE <- as.Date("2022-05-09")
FTX_DATE <- as.Date("2022-11-11")

# Clean theme for publication
theme_clean <- function() {
    theme_minimal(base_size = 12) +
    theme(
        text = element_text(family = "sans"),
        plot.title = element_text(size = 14, face = "bold", hjust = 0),
        plot.subtitle = element_text(size = 11, color = "gray40", hjust = 0),
        axis.title = element_text(size = 11),
        axis.text = element_text(size = 10),
        panel.grid.minor = element_blank(),
        panel.grid.major = element_line(color = "gray90"),
        legend.position = "none",
        plot.margin = margin(10, 15, 10, 10)
    )
}

# ------------------------------------------------------------------------------
# MAIN
# ------------------------------------------------------------------------------

main <- function() {
    log_info("Creating publication-quality figures...")
    
    # Load data
    data <- read_csv(INPUT_FILE, show_col_types = FALSE)
    
    if (!dir.exists(OUTPUT_DIR)) dir.create(OUTPUT_DIR, recursive = TRUE)
    
    # -------------------------------------------------------------------------
    # Figure 1: Rolling Variance Time Series
    # Simple, clean visualization of the volatility-of-volatility metric
    # -------------------------------------------------------------------------
    
    log_info("Creating Figure 1: Rolling Variance Time Series")
    
    # Scale for readability
    data$rolling_var_scaled <- data$rolling_var * 1e6
    
    fig1 <- ggplot(data, aes(x = date, y = rolling_var_scaled)) +
        geom_line(color = "#2c3e50", linewidth = 0.5, alpha = 0.9) +
        # Mark Terra/Luna crash
        geom_vline(xintercept = TERRA_DATE, linetype = "dashed", 
                   color = "#e74c3c", linewidth = 0.8) +
        annotate("text", x = TERRA_DATE - 30, y = max(data$rolling_var_scaled, na.rm = TRUE) * 0.95,
                 label = "Terra/Luna", hjust = 1, size = 3.5, color = "#e74c3c") +
        # Mark FTX crash
        geom_vline(xintercept = FTX_DATE, linetype = "dashed", 
                   color = "#e74c3c", linewidth = 0.8) +
        annotate("text", x = FTX_DATE + 15, y = max(data$rolling_var_scaled, na.rm = TRUE) * 0.95,
                 label = "FTX", hjust = 0, size = 3.5, color = "#e74c3c") +
        labs(
            title = "Rolling Variance of Total Persistence",
            subtitle = "50-day window | Higher values indicate increasing topological instability",
            x = NULL,
            y = expression("Variance " (times ~ 10^{-6}))
        ) +
        scale_x_date(date_breaks = "3 months", date_labels = "%b %Y") +
        theme_clean() +
        theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    ggsave(file.path(OUTPUT_DIR, "rolling_variance_timeseries.png"), 
           fig1, width = 10, height = 5, dpi = 300, bg = "white")
    
    log_info("  Saved: rolling_variance_timeseries.png")
    
    # -------------------------------------------------------------------------
    # Figure 2: Pre-Crash Trend Comparison
    # Side-by-side comparison of Terra/Luna vs FTX pre-crash periods
    # -------------------------------------------------------------------------
    
    log_info("Creating Figure 2: Pre-Crash Trend Comparison")
    
    # Extract pre-crash periods
    pre_terra <- data %>%
        filter(date >= TERRA_DATE - 100, date < TERRA_DATE) %>%
        mutate(
            days_to_crash = as.numeric(date - TERRA_DATE),
            event = "Terra/Luna (100 days prior)"
        )
    
    pre_ftx <- data %>%
        filter(date >= FTX_DATE - 250, date < FTX_DATE) %>%
        mutate(
            days_to_crash = as.numeric(date - FTX_DATE),
            event = "FTX (250 days prior)"
        )
    
    # Normalize for comparison (z-score within each period)
    pre_terra <- pre_terra %>%
        mutate(rolling_var_norm = (rolling_var - mean(rolling_var, na.rm = TRUE)) / 
                                   sd(rolling_var, na.rm = TRUE))
    
    pre_ftx <- pre_ftx %>%
        mutate(rolling_var_norm = (rolling_var - mean(rolling_var, na.rm = TRUE)) / 
                                   sd(rolling_var, na.rm = TRUE))
    
    # Panel A: Terra/Luna
    panel_a <- ggplot(pre_terra, aes(x = days_to_crash, y = rolling_var_norm)) +
        geom_line(color = "gray50", linewidth = 0.4) +
        geom_smooth(method = "lm", color = "#27ae60", fill = "#27ae60", 
                    alpha = 0.2, linewidth = 1) +
        geom_vline(xintercept = 0, linetype = "dashed", color = "#e74c3c") +
        labs(
            title = "(A) Pre-Terra/Luna Crash",
            subtitle = expression(paste("Mann-Kendall ", tau, " = +0.76, ", italic(p), " < 0.0001")),
            x = "Days to crash",
            y = "Normalized variance"
        ) +
        annotate("text", x = -50, y = 2, label = "Increasing trend", 
                 color = "#27ae60", size = 3.5, fontface = "bold") +
        theme_clean()
    
    # Panel B: FTX
    panel_b <- ggplot(pre_ftx, aes(x = days_to_crash, y = rolling_var_norm)) +
        geom_line(color = "gray50", linewidth = 0.4) +
        geom_smooth(method = "lm", color = "#3498db", fill = "#3498db", 
                    alpha = 0.2, linewidth = 1) +
        geom_vline(xintercept = 0, linetype = "dashed", color = "#e74c3c") +
        labs(
            title = "(B) Pre-FTX Crash",
            subtitle = expression(paste("Mann-Kendall ", tau, " = -0.48, ", italic(p), " < 0.0001")),
            x = "Days to crash",
            y = "Normalized variance"
        ) +
        annotate("text", x = -125, y = -1.5, label = "Decreasing trend", 
                 color = "#3498db", size = 3.5, fontface = "bold") +
        theme_clean()
    
    # Combine
    fig2 <- panel_a + panel_b +
        plot_annotation(
            title = "Pre-Crash Trends in Rolling Variance of Persistence",
            theme = theme(
                plot.title = element_text(size = 14, face = "bold", hjust = 0.5)
            )
        )
    
    ggsave(file.path(OUTPUT_DIR, "precrash_comparison.png"), 
           fig2, width = 12, height = 5, dpi = 300, bg = "white")
    
    log_info("  Saved: precrash_comparison.png")
    
    # -------------------------------------------------------------------------
    # Clean up old figures
    # -------------------------------------------------------------------------
    
    old_files <- c("lp_norms_timeseries.png", "spectral_analysis.png", "precrash_trends.png")
    for (f in old_files) {
        fp <- file.path(OUTPUT_DIR, f)
        if (file.exists(fp)) {
            file.remove(fp)
            log_info("  Removed old file: %s", f)
        }
    }
    
    log_info("=== Figures complete ===")
}

# Run
main()

message("\n", paste(rep("=", 60), collapse = ""))
message("Figures saved to: ", OUTPUT_DIR)
message("  - rolling_variance_timeseries.png")
message("  - precrash_comparison.png")
message(paste(rep("=", 60), collapse = ""))
