# Topological Data Analysis of the 2022 FTX Crash

**Applying the Gidea & Katz (2017) methodology to detect early warning signals of the FTX cryptocurrency collapse.**

## Project Overview

This project applies Topological Data Analysis (TDA) to daily log-returns of major cryptocurrencies during 2021–2023 to detect precursors of the November 2022 FTX crash. We adapt the methodology from:

> Gidea, M., & Katz, Y. (2017). *Topological Data Analysis of Financial Time Series: Landscapes of Crashes.* arXiv:1703.04385.

### Hypothesis

Persistence landscape norms (L¹ and L²) computed from sliding windows of log-returns exhibit significant growth prior to major market crashes, providing early warning signals. The FTX collapse offers a unique test case due to its systemic nature and the availability of high-frequency crypto data.

## Data

| Asset | Symbol | Role in Analysis |
|-------|--------|------------------|
| Bitcoin | BTC-USD | Market Beta (the "S&P 500" of crypto) |
| Ethereum | ETH-USD | DeFi Infrastructure (the "Nasdaq" of crypto) |
| Binance Coin | BNB-USD | Rival Exchange (Binance) |
| Solana | SOL-USD | Systemic Risk Vector (FTX/Alameda exposure) |

**Time Period:** 2021-01-01 to 2023-01-01

**Data Source:** Yahoo Finance via `quantmod`

## Methodology

1. **Data Ingestion:** Fetch daily prices, compute log-returns
2. **Point Cloud Construction:** Sliding window (w=50 days) over d=4 time series
3. **Filtration:** Vietoris-Rips complex
4. **Persistence:** Compute persistence diagrams (H₁ homology)
5. **Landscapes:** Transform diagrams to persistence landscapes
6. **Norms:** Calculate L¹ and L² norms
7. **Volatility Analysis:** Compute rolling variance and low-frequency spectral power of L^p norms
8. **Trend Detection:** Mann-Kendall tests to identify statistically significant trends in volatility measures

**Key Insight:** This approach detects *instability* in the market rather than predicting crashes directly. The early warning signal lies in the rising volatility of topological complexity measures, not in the norms themselves.

## Installation

```r
# Install required packages
source("install_packages.R")
```

## Usage

```r
# Step 1: Fetch and process cryptocurrency data
source("src/data/get_data.R")

# Step 2: Compute persistence landscape norms
source("src/features/compute_landscapes.R")

# Step 3: Spectral analysis and Mann-Kendall trend tests
source("src/models/spectral_analysis.R")

# Step 4: Generate final visualization
source("src/visualization/plot_tda_results.R")
```

## Project Structure

```
ftx-crash-analysis-2022/
├── README.md
├── install_packages.R      # Dependency management
├── data/
│   ├── raw/                # Immutable original data (per-asset CSVs)
│   ├── interim/            # Intermediate transformations
│   └── processed/          # Canonical log-returns (ftx_crypto_log_returns.csv)
├── src/
│   ├── data/               # Data ingestion scripts
│   ├── features/           # Point cloud & window construction
│   ├── models/             # TDA pipeline (persistence, landscapes)
│   └── visualization/      # Plotting scripts
├── notebooks/              # Exploratory analysis
├── models/                 # Saved persistence diagrams
├── reports/
│   └── figures/            # Generated visualizations
├── tests/                  # Unit tests
└── docs/                   # Reference materials (Gidea & Katz 2017 paper)
```

## Key Dates

| Date | Event |
|------|-------|
| 2021-11-10 | Bitcoin ATH (~$69k), market peak |
| 2022-05-09 | Terra/Luna collapse begins |
| 2022-06-13 | Celsius halts withdrawals |
| 2022-11-02 | CoinDesk exposes Alameda balance sheet |
| 2022-11-06 | CZ announces FTT sell-off |
| 2022-11-08 | FTX halts withdrawals |
| 2022-11-11 | FTX files for bankruptcy |

## Why These Assets?

- **BTC-USD (Bitcoin):** The market benchmark. All crypto correlates with Bitcoin in stress periods.
- **ETH-USD (Ethereum):** Represents the DeFi ecosystem; second-largest by market cap.
- **BNB-USD (Binance Coin):** The rival exchange token. Binance's CZ triggered the FTX bank run.
- **SOL-USD (Solana):** Heavy FTX/Alameda exposure. Alameda held ~$1B in SOL; it crashed 60%+ during FTX collapse.

## References

- Gidea, M., & Katz, Y. (2017). Topological Data Analysis of Financial Time Series: Landscapes of Crashes.
- Bubenik, P. (2015). Statistical Topological Data Analysis using Persistence Landscapes.

## License

MIT
