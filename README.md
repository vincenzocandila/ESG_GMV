---
output:
  html_document: default
  pdf_document: default
---
# Replication Package

## ESG-Based Global Minimum Variance Portfolios: Evidence from Allocation Weights, Performance Metrics, and Stochastic Dominance

Aldieri L., Amendola A. and V. Candila (2026),  
*Applied Stochastic Models in Business and Industry.*

---

## 📅 Assembly Date and Contact

**Package assembled:** 23 December 2026  
**Contact:** Vincenzo Candila — vcandila@unisa.it  
*(Please reach out for any questions about the code or data)*

---

## 🗂️ Repository Structure

```
ESG_GMV/
├── README.md
├── main_replication.R
├── functions.R
└── Data/
    └── russell_3000_constituents.csv

```

---

## 💻 Computing Environment

- **Language:** R version 4.6.1
- **Operating system:** Windows 11 (code is platform-independent)

### Required R packages

### Required R packages

| Package          | Version (used) | Purpose |
|------------------|----------------|---------|
| `highfrequency`  | 1.0.3          | Computation of daily log-returns via `makeReturns` |
| `quantmod`       | 0.4.29         | Download of historical stock prices from Yahoo Finance |
| `xts`            | 0.14.2         | Financial time series management |
| `RiskPortfolios` | 4.6.2          | Global Minimum Variance portfolio optimization via `optimalPortfolio` |
| `dccmidas`       | 0.1.3          | cDCC model estimation with GARCH and GJR-GARCH specifications via `dcc_fit` |
| `dplyr`          | 1.2.1          | Data manipulation and ESG dataset preparation |
| `sandwich`       | 3.1.3          | HAC covariance matrix estimation |
| `lmtest`         | 0.9.40         | Statistical inference using HAC standard errors via `coeftest` |
| `stodom`         | 0.0.1          | First- and second-order stochastic dominance tests |                   



Install all packages at once with:

```r
install.packages(
  c(
    "highfrequency",
    "quantmod",
    "xts",
    "RiskPortfolios",
    "dccmidas",
    "dplyr",
    "sandwich",
    "lmtest",
    "stodom"
  )
)
```

No environment manager (e.g., `renv`) was used. To record a snapshot of your installed versions, run `sessionInfo()` in R after installing the packages.


---

## 💾 Data

The empirical analysis relies on three data sources, covering the period 2015–2024.

### MSCI ESG Ratings

The ESG ratings used in this paper were obtained from MSCI
(https://www.msci.com/data-and-analytics/sustainability-solutions/esg-ratings)
and are subject to licensing restrictions. Therefore, these data cannot be
redistributed as part of the replication package and must be obtained
independently by users with access to MSCI ESG Ratings data.

For full replication, the annual ESG datasets should be placed in the
`Data/` directory and named as follows:

- `ESG_2015.csv`
- `ESG_2016.csv`
- ...
- `ESG_2024.csv`

Each CSV file should contain at least the following variables:

| Variable | Description |
|----------|-------------|
| `ISSUER_NAME` | Company name |
| `ISSUERID` | Unique issuer identifier |
| `ISSUER_TICKER` | Company ticker symbol |
| `ISSUER_CUSIP` | CUSIP identifier |
| `ISSUER_SEDOL` | SEDOL identifier |
| `ISSUER_ISIN` | ISIN identifier |
| `ISSUER_CNTRY_DOMICILE` | Country of domicile |
| `AS_OF_DATE` | Reference date of the data |
| `IVA_INDUSTRY` | MSCI ESG rating industry |
| `IVA_RATING_DATE` | Publication date of the ESG rating |
| `IVA_COMPANY_RATING` | MSCI ESG rating |

Companies are classified into three ESG categories:

- **Leader:** AA and AAA;
- **Average:** BB, BBB, and A;
- **Laggard:** CCC and B.

The ESG classification is performed automatically by `main_replication.R`.

### Russell 3000 investment universe

The investment universe is identified using the holdings of the
iShares Russell 3000 ETF:

https://www.ishares.com/us/products/239714/ishares-russell-3000-etf

The original CSV file was downloaded on January 5, 2026,
and is included in this repository as
`Data/russell_3000_constituents.csv`.

Since ETF holdings change over time, the archived file should be used
rather than a newly downloaded version.

### Historical stock prices

Daily historical stock prices are obtained from Yahoo Finance
(https://finance.yahoo.com/) using the `getSymbols` function
of the `quantmod` R package.

The download procedure is implemented directly in
`main_replication.R`. Therefore, users do not need to
download stock prices manually.

Daily log-returns are computed from adjusted closing prices.
Only assets with at least 251 daily price observations
are retained for each reference year.

The downloaded stock prices and the corresponding ESG data
are saved locally in the `Data/` directory as
`russell_assets_YEAR.RData`.

These intermediate files are not included in the repository
because they contain proprietary MSCI ESG Ratings data.

### Data availability and reproducibility

Full replication of the empirical analysis requires access
to the proprietary MSCI ESG Ratings data.

Minor numerical differences may arise when replicating the
analysis due to revisions in historical stock prices,
changes in data availability, or differences in R package versions.

---

## 🔄 Workflow

The replication workflow is organized into three main stages:

1. **Data preparation**
   - Import the annual MSCI ESG Ratings datasets.
   - Identify the investment universe using the Russell 3000 ETF holdings.
   - Download historical stock prices from Yahoo Finance.
   - Compute daily log-returns and classify assets into the three ESG categories.
   - Repeat this stage for each year from 2015 to 2024.

2. **Portfolio simulations**
   - Randomly select assets for the four portfolio configurations
     (Fully Balanced, Leader-only, Average-only, and Laggard-only).
   - Estimate the cDCC models and compute daily GMV portfolio weights,
     returns, and conditional variances.
   - Perform 10,000 simulations per year for the baseline analysis
     (GARCH specification) and 5,000 simulations per year for the
     robustness analysis (GJR-GARCH specification).
   - Intermediate results are automatically saved every 50 simulations.
   - Since simulations are conducted independently for each year,
     users may distribute the computational workload across multiple
     R sessions or machines.

3. **Replication of tables and figures**
   - Analysis of ESG portfolio weights (Figure 1).
   - Portfolio performance comparisons (Table 2).
   - Stochastic dominance analysis (Table 3 and Figures 2–3).
   - Robustness analysis, including alternative risk-aversion parameters,
     transaction costs, and the GJR-GARCH specification
     (Table 4 and Figure 4).

All tables and figures can be generated from the previously saved
simulation results without re-estimating the cDCC models.

---

## ⏱️ Hardware and Expected Runtime

The replication code was tested on a dedicated workstation equipped
with an Intel(R) Core(TM) i7-14700K @ 3.40 GHz
(20 cores, 28 threads) and 32 GB RAM.

| Stage | Approximate runtime per year |
|-------|------------------------------|
| Baseline portfolio simulations (10,000 iterations) | 48–50 hours |
| Robustness portfolio simulations (5,000 iterations) | 30–33 hours |

The reported runtimes refer to the simultaneous execution of ten
independent R sessions, one for each year (2015–2024).

Each simulation iteration involves the estimation of four cDCC models
and the computation of the corresponding GMV portfolios.

The portfolio simulation stage represents the most computationally
intensive part of the replication workflow.

Actual computation times may vary depending on hardware specifications,
data availability, model convergence, and R package versions.

---

## 📜 Licence

The code in this repository is shared for academic reproducibility
purposes. If you use it, please cite the paper:

> Aldieri L., Amendola A. and V. Candila (2026),
> "ESG-Based Global Minimum Variance Portfolios: Evidence from
> Allocation Weights, Performance Metrics, and Stochastic Dominance",
> *Applied Stochastic Models in Business and Industry*.

The proprietary MSCI ESG Ratings data are not included in this
repository and remain subject to their original licensing restrictions.