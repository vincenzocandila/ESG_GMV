
#### Load libraries

library(highfrequency)		# Package version: 1.0.3
library(quantmod)				# Package version: 0.4.29
library(xts)					# Package version: 0.14.2
library(RiskPortfolios)		# Package version: 4.6.2
library(dccmidas)				# Package version: 0.1.3
library(dplyr)				# Package version: 1.2.1
library(sandwich)				# Package version: 3.1.3
library(lmtest)				# Package version: 0.9.40
library(stodom)				# Package version: 0.0.1

#### Source function

source("functions.R")

#### ESG data

# Reference year (2015-2024)
year <- 2024

# Import MSCI ESG Ratings data.
# These data are proprietary and cannot be publicly distributed.
# Users with access to MSCI ESG Ratings data should place the
# corresponding annual CSV files (ESG_2015.csv, ..., ESG_2024.csv)
# in the "Data" folder.
# Further information on MSCI ESG Ratings is available at:
# https://www.msci.com/data-and-analytics/sustainability-solutions/esg-ratings

db_1 <- read.csv(
  file.path("Data", paste0("ESG_", year, ".csv")),
  sep = ","
)

dim(db_1)

# Select US-domiciled companies
db_us <- subset(db_1, ISSUER_CNTRY_DOMICILE == "US")
dim(db_us)

db_us <- subset(db_1, ISSUER_CNTRY_DOMICILE == "US")
dim(db_us)

# Retain the following 11 variables:
# ISSUER_NAME           : Company name
# ISSUERID              : Unique issuer identifier
# ISSUER_TICKER         : Company ticker symbol
# ISSUER_CUSIP          : CUSIP identifier
# ISSUER_SEDOL          : SEDOL identifier
# ISSUER_ISIN           : ISIN identifier
# ISSUER_CNTRY_DOMICILE : Country of domicile
# AS_OF_DATE            : Reference date of the data
# IVA_INDUSTRY          : MSCI ESG rating industry
# IVA_RATING_DATE       : Publication date of the ESG rating
# IVA_COMPANY_RATING    : ESG rating (AAA, AA, A, BBB, BB, B, CCC)

db_us <- db_us[, c(
  "ISSUER_NAME",
  "ISSUERID",
  "ISSUER_TICKER",
  "ISSUER_CUSIP",
  "ISSUER_SEDOL",
  "ISSUER_ISIN",
  "ISSUER_CNTRY_DOMICILE",
  "AS_OF_DATE",
  "IVA_INDUSTRY",
  "IVA_RATING_DATE",
  "IVA_COMPANY_RATING"
)]

#### Russell 3000 data

# The Russell 3000 investment universe is identified using the
# holdings of the iShares Russell 3000 ETF.
# Source:
# https://www.ishares.com/us/products/239714/ishares-russell-3000-etf
#
# The original CSV file was downloaded on January 5, 2026,
# and is provided in the "Data" folder of this repository.
# Since ETF holdings change over time, the archived file
# should be used to ensure the reproducibility of the results.

db_2 <- read.csv(
  file = file.path("Data", "russell_3000_constituents.csv"),
  sep = ";"
)

# Retain US equity holdings
db_2 <- subset(db_2, Location == "United States" & Asset.Class == "Equity")

# Rename the ticker column to match the MSCI dataset
colnames(db_2)[1] <- "ISSUER_TICKER"

head(db_2)
dim(db_2)

# Merge MSCI ESG Ratings data with Russell 3000 ETF holdings
# Retain all companies in the selected investment universe,
# including those without an available ESG rating.

db_f <- merge(db_us, db_2, by = "ISSUER_TICKER", all.y = TRUE)

# For each ticker, retain only the most recent observation
# based on the AS_OF_DATE variable.

db_unique <- db_f %>%
  arrange(ISSUER_TICKER, desc(AS_OF_DATE)) %>%
  group_by(ISSUER_TICKER) %>%
  slice(1) %>%
  ungroup()

# Convert the resulting tibble into a data frame
db_unique <- as.data.frame(db_unique)

# Remove observations with missing values
db_unique <- db_unique[complete.cases(db_unique), ]

# Check the dimensions of the resulting dataset
dim(db_unique)

# Display the frequency distribution of MSCI ESG ratings
table(db_unique$IVA_COMPANY_RATING)

#### ESG classification

# Classify companies into three groups based on their MSCI ESG ratings:
# Laggard: CCC and B
# Average: BB, BBB, and A
# Leader:  AA and AAA

db_unique$ESG_grouped <- ifelse(
  db_unique$IVA_COMPANY_RATING %in% c("AA", "AAA"), "Leader",
  ifelse(
    db_unique$IVA_COMPANY_RATING %in% c("CCC", "B"), "Laggard",
    "Average"
  )
)

# Display the frequency distribution of the three ESG groups
table(db_unique$ESG_grouped)

#### Download daily stock prices

options("getSymbols.warning4.0" = FALSE)
options("getSymbols.yahoo.warning" = FALSE)

# Identify the last trading day of the previous year
# using the S&P 500 index as a reference for the US trading calendar.

sp500 <- getSymbols(
  "^GSPC",
  from = paste0(year - 1, "-12-01"),
  to = paste0(year, "-01-01"),
  auto.assign = FALSE
)

from <- as.character(last(index(sp500)))

# Set the end date to include the entire reference year
# (the end date is exclusive in Yahoo Finance).

to <- paste0(year + 1, "-01-01")

# Display the selected dates
from
to

# Initialize the list of assets and the data frame
# recording unsuccessful downloads.

tickers <- as.character(db_unique$ISSUER_TICKER)

assets <- vector("list", length(tickers))

fails <- data.frame(
  i = integer(),
  ticker = character(),
  msg = character(),
  stringsAsFactors = FALSE
)

# Download daily stock prices from Yahoo Finance

for (i in seq_along(tickers)) {
  tk <- tickers[i]

  out <- tryCatch(
    getSymbols(tk, from = from, to = to,
               auto.assign = FALSE, warnings = FALSE),
    error = function(e) e
  )

  if (inherits(out, "error")) {
    fails <- rbind(
      fails,
      data.frame(i = i, ticker = tk, msg = conditionMessage(out))
    )
    message(sprintf("[%d] FAIL %s", i, tk))
    next
  }

  assets[[i]] <- out
  message(sprintf("[%d] OK %s", i, tk))
}

length(assets)
length(tickers)

# Remove assets for which the download was unsuccessful

if (nrow(fails) > 0) {
  assets <- assets[-fails$i]
  db_unique <- db_unique[-fails$i, ]
  tickers <- tickers[-fails$i]
}

# Assign ticker symbols to the list of assets
names(assets) <- tickers

# Check the dimensions of the resulting objects
length(assets)
length(tickers)
dim(db_unique)

# Save the downloaded stock prices and the corresponding ESG data.
# This file is not publicly distributed because it contains
# proprietary MSCI ESG Ratings data.

save(
  assets, db_unique, tickers,
  file = file.path("Data", paste0("russell_assets_", year, ".RData"))
)

#### Load and filter asset price data

# Load the stock prices and the corresponding ESG data
# for the reference year.

load(file.path("Data", paste0("russell_assets_", year, ".RData")))

length(assets)
length(tickers)

# Compute the number of daily price observations for each asset

len <- rep(NA, length(assets))

for (i in seq_along(assets)) {
  len[i] <- nrow(assets[[i]])
}

# Display the distribution of the number of observations
table(len)

# Exclude assets with insufficient price history.
# Only assets with at least 251 daily price observations
# are retained in the analysis.

to_remove <- which(len < 251)

# Remove the identified assets and their corresponding ESG data
if (length(to_remove) > 0) {
  assets <- assets[-to_remove]
  tickers <- tickers[-to_remove]
  db_unique <- db_unique[-to_remove, ]
}

# Check the dimensions of the resulting objects
dim(db_unique)
length(assets)
length(tickers)


#### Daily return computation

# Compute daily log-returns using adjusted closing prices
# and retain only observations belonging to the reference year.

r_t <- vector("list", length(assets))

for (i in seq_along(assets)) {
  r_t[[i]] <- makeReturns(assets[[i]][, 6])[as.character(year)]
}

length(r_t)

# Assign ticker symbols to the list of daily returns
names(r_t) <- tickers

# Prepare the corresponding ESG dataset
db <- db_unique

colnames(db)[1] <- "Tick"

head(db)

############################################################
#### Portfolio simulations
############################################################

# Set the random seed for reproducibility
set.seed(123)

# Number of portfolio simulations per year
n_sim <- 10000

# Number of assets in each portfolio
n_assets <- 15

# Maximum number of cDCC estimation attempts
max_iter <- 10

# Univariate conditional variance specification:
# "sGARCH"   : baseline analysis
# "gjrGARCH" : robustness analysis

univ_model <- "sGARCH"

#### Initialization of output objects

# Portfolio naming convention:
# Full   = Fully Balanced (5 assets from each ESG category)
# Low    = ESG Leader  (AA, AAA)
# Medium = ESG Average (BB, BBB, A)
# High   = ESG Laggard (CCC, B)
#
# Low, Medium, and High refer to ESG risk levels.
# The original naming convention is retained for compatibility
# with the subsequent analysis scripts.

# Aggregated ESG weights for the Fully Balanced portfolio
opt_weights_gmv_full <- vector("list", n_sim)

# Daily GMV portfolio weights
weights_gmv_full   <- vector("list", n_sim)
weights_gmv_low    <- vector("list", n_sim)
weights_gmv_medium <- vector("list", n_sim)
weights_gmv_high   <- vector("list", n_sim)

# Daily GMV portfolio returns
ret_gmv_full   <- vector("list", n_sim)
ret_gmv_low    <- vector("list", n_sim)
ret_gmv_medium <- vector("list", n_sim)
ret_gmv_high   <- vector("list", n_sim)

# Daily GMV portfolio conditional variances
var_gmv_full   <- vector("list", n_sim)
var_gmv_low    <- vector("list", n_sim)
var_gmv_medium <- vector("list", n_sim)
var_gmv_high   <- vector("list", n_sim)

#### Output file

# Create the output directory if it does not exist
dir.create("Results", showWarnings = FALSE)

# Define the output filename according to the reference year
# and the univariate conditional variance specification

filename <- file.path(
  "Results",
  paste0("est_", univ_model, "_", year, ".RData")
)


############################################################
#### Main simulation loop
############################################################

Start <- Sys.time()

for (i in seq_len(n_sim)) {

  # Randomly select assets for the four portfolio configurations
  selected <- sample_tickers(db, n_assets)

  # Estimate the cDCC model for each portfolio configuration
  est_full <- estimate_cdcc(
    r_t, db, selected$full, "full",
    n_assets, max_iter, univ_model
  )

  est_low <- estimate_cdcc(
    r_t, db, selected$low, "low",
    n_assets, max_iter, univ_model
  )

  est_medium <- estimate_cdcc(
    r_t, db, selected$medium, "medium",
    n_assets, max_iter, univ_model
  )

  est_high <- estimate_cdcc(
    r_t, db, selected$high, "high",
    n_assets, max_iter, univ_model
  )


  # Compute the GMV portfolios
  gmv_full <- compute_gmv(
    est_full$H_t, est_full$RET, est_full$tickers
  )

  gmv_low <- compute_gmv(
    est_low$H_t, est_low$RET, est_low$tickers
  )

  gmv_medium <- compute_gmv(
    est_medium$H_t, est_medium$RET, est_medium$tickers
  )

  gmv_high <- compute_gmv(
    est_high$H_t, est_high$RET, est_high$tickers
  )


  # Aggregate the optimal weights by ESG category
  # for the Fully Balanced portfolio
  opt_weights_gmv_full[[i]] <- aggregate_weights(gmv_full$weights)


  # Store daily optimal portfolio weights
  weights_gmv_full[[i]]   <- gmv_full$weights
  weights_gmv_low[[i]]    <- gmv_low$weights
  weights_gmv_medium[[i]] <- gmv_medium$weights
  weights_gmv_high[[i]]   <- gmv_high$weights


  # Store daily portfolio returns
  ret_gmv_full[[i]]   <- gmv_full$returns
  ret_gmv_low[[i]]    <- gmv_low$returns
  ret_gmv_medium[[i]] <- gmv_medium$returns
  ret_gmv_high[[i]]   <- gmv_high$returns


  # Store daily conditional portfolio variances
  var_gmv_full[[i]]   <- gmv_full$variance
  var_gmv_low[[i]]    <- gmv_low$variance
  var_gmv_medium[[i]] <- gmv_medium$variance
  var_gmv_high[[i]]   <- gmv_high$variance

  # Display simulation progress
  elapsed <- as.numeric(
    difftime(Sys.time(), Start, units = "secs")
  )

  cat(sprintf(
    "Year: %d | Model: %s | Simulation: %d/%d (%.2f%%) | Elapsed: %.2f min\n",
    year,
    univ_model,
    i,
    n_sim,
    100 * i / n_sim,
    elapsed / 60
  ))

  flush.console()


  # Save intermediate results every 50 simulations
  # and at the end of the simulation loop
  if (i %% 50 == 0 || i == n_sim) {

    save(
      i,
      opt_weights_gmv_full,

      ret_gmv_full, var_gmv_full,
      ret_gmv_low, var_gmv_low,
      ret_gmv_medium, var_gmv_medium,
      ret_gmv_high, var_gmv_high,

      weights_gmv_full,
      weights_gmv_low,
      weights_gmv_medium,
      weights_gmv_high,

      file = filename
    )

  }

}

# Report the total computation time
End <- Sys.time() - Start
End

############################################################
#### RQ1: Analysis of ESG portfolio weights
############################################################

#### Static analysis

# Univariate conditional variance specification:
# "sGARCH"   : baseline analysis
# "gjrGARCH" : robustness analysis

univ_model <- "sGARCH"

# Reference years
years <- 2015:2024

# Significance level
alpha <- 0.05

for (year in years) {

  #### Load results

  filename <- file.path(
    "Results",
    paste0("est_", univ_model, "_", year, ".RData")
  )

  load(filename)


  # Compare the average portfolio weights assigned to the
  # three ESG categories within the Fully Balanced GMV portfolio.
  #
  # Pairwise comparisons are based on intercept-only regressions
  # of daily weight differences, using HAC standard errors.

  opt_weights_list <- opt_weights_gmv_full

  # Initialize the classification vector
  labels <- character(length(opt_weights_list))

  for (i in seq_along(opt_weights_list)) {

    mat <- opt_weights_list[[i]]

    # Extract daily portfolio weights by ESG category
    x1 <- mat[, "Low"]     # Leader
    x2 <- mat[, "Medium"]  # Average
    x3 <- mat[, "High"]    # Laggard


    # Pairwise comparison: Leader vs Average
    reg_l_m <- lm(x1 - x2 ~ 1)
    test_l_m <- coeftest(reg_l_m, vcov. = vcovHAC)

    beta_l_m <- test_l_m[1, 1]
    pval_l_m <- test_l_m[1, 4]


    # Pairwise comparison: Leader vs Laggard
    reg_l_h <- lm(x1 - x3 ~ 1)
    test_l_h <- coeftest(reg_l_h, vcov. = vcovHAC)

    beta_l_h <- test_l_h[1, 1]
    pval_l_h <- test_l_h[1, 4]


    # Pairwise comparison: Average vs Laggard
    reg_m_h <- lm(x2 - x3 ~ 1)
    test_m_h <- coeftest(reg_m_h, vcov. = vcovHAC)

    beta_m_h <- test_m_h[1, 1]
    pval_m_h <- test_m_h[1, 4]


    # Classify each portfolio according to the ESG category
    # receiving a significantly higher average weight
    # than both other categories

    if (pval_l_m < alpha && beta_l_m > 0 &&
        pval_l_h < alpha && beta_l_h > 0) {

      labels[i] <- "Leader > others"

    } else if (pval_l_m < alpha && beta_l_m < 0 &&
               pval_m_h < alpha && beta_m_h > 0) {

      labels[i] <- "Average > others"

    } else if (pval_l_h < alpha && beta_l_h < 0 &&
               pval_m_h < alpha && beta_m_h < 0) {

      labels[i] <- "Laggard > others"

    } else {

      labels[i] <- "No dominance"

    }


    # Display progress
    if (i %% 500 == 0 || i == length(opt_weights_list)) {

      cat(sprintf(
        "RQ1 | Static analysis | Year: %d | Model: %s | Portfolio: %d/%d\n",
        year,
        univ_model,
        i,
        length(opt_weights_list)
      ))

      flush.console()

    }

  }


  #### Summary of the classification results

  cat(sprintf("\nYear: %d | Model: %s\n", year, univ_model))

  # Absolute frequencies
  print(table(labels))

  # Relative frequencies
  print(prop.table(table(labels)))

  # Percentage frequencies
  print(round(prop.table(table(labels)) * 100, 2))


  #### Save classification results

  save(
    labels,
    file = file.path(
      "Results",
      paste0("labels_weights_", univ_model, "_", year, ".RData")
    )
  )

  # Release memory before loading the next year
  rm(opt_weights_list, opt_weights_gmv_full,
     ret_gmv_full, var_gmv_full,
     ret_gmv_low, var_gmv_low,
     ret_gmv_medium, var_gmv_medium,
     ret_gmv_high, var_gmv_high,
     weights_gmv_full, weights_gmv_low,
     weights_gmv_medium, weights_gmv_high)

  invisible(gc())

}




############################################################
#### IMPORTANT: Repeat the annual analysis for each year
############################################################

# Before proceeding with the following sections, repeat all
# the preceding steps (data preparation, portfolio simulations,
# and ESG weight classification) for each year from 2015 to 2024.
#
# The subsequent analyses require the annual simulation and
# classification results to be available in the "Results" folder.

############################################################
#### RQ1: Analysis of ESG portfolio weights
#### Static analysis: graphical representation
############################################################

# Reference years
years <- 2015:2024

#### Load annual classification results

labels_list <- lapply(years, function(y) {

  env <- new.env()

  load(
    file.path(
      "Results",
      paste0("labels_weights_", univ_model, "_", y, ".RData")
    ),
    envir = env
  )

  return(env$labels)

})

names(labels_list) <- as.character(years)


#### Define category ordering and colors

desired_order <- c(
  "Leader > others",
  "Average > others",
  "Laggard > others",
  "No dominance"
)

cols <- c(
  "Leader > others"  = "green",
  "Average > others" = "gold",
  "Laggard > others" = "red3",
  "No dominance"     = "white"
)


#### Compute annual percentage frequencies

perc_mat <- sapply(labels_list, function(x) {

  prop.table(
    table(factor(x, levels = desired_order))
  ) * 100

})

# Compute average percentages across years
mean_col <- rowMeans(perc_mat, na.rm = TRUE)

# Add the full-period average
perc_mat <- cbind(perc_mat, mean_col)

colnames(perc_mat)[ncol(perc_mat)] <- paste0(
  min(years), "-", max(years)
)


############################################################
#### Figure 1: Dominance of ESG portfolio weights
############################################################

# Create the output directory if it does not exist
dir.create("Figures", showWarnings = FALSE)

# Save the stacked barplot
pdf(
  file = file.path(
    "Figures",
    paste0("dominance_", univ_model, ".pdf")
  ),
  width = 16,
  height = 9
)

# Increase the right margin to accommodate the legend
par(mar = c(5, 5, 4, 9))
par(xpd = NA)

# Stacked barplot
bp <- barplot(
  perc_mat,
  beside = FALSE,
  col = cols[rownames(perc_mat)],
  border = "black",
  ylim = c(0, 100),
  ylab = "Percentage (%)",
  xlab = "Year",
  main = "",
  las = 1
)

# Add percentage labels within each bar
for (j in seq_len(ncol(perc_mat))) {

  cum_height <- 0

  for (i in seq_len(nrow(perc_mat))) {

    value <- perc_mat[i, j]

    # Display labels only for percentages of at least 3%
    if (value >= 3) {

      text(
        x = bp[j],
        y = cum_height + value / 2,
        labels = sprintf("%.1f%%", value),
        cex = 0.75
      )

    }

    cum_height <- cum_height + value

  }

}

# Add the legend outside the plotting area
legend(
  "right",
  inset = c(-0.1, 0),
  legend = desired_order,
  fill = cols[desired_order],
  bty = "n",
  cex = 0.9
)

dev.off()


############################################################
#### RQ2: Performance of single-category GMV portfolios
############################################################

# Research Question:
# Among the three single-category portfolio configurations
# (Leader-only, Average-only, Laggard-only), which one delivers
# the best performance in terms of portfolio variance,
# utility, and Sharpe ratio?

# Portfolio performance is evaluated through three measures:
# - Average mean conditional variance
# - Annualized mean-variance utility
# - Annualized Sharpe ratio
#
# Pairwise comparisons are based on Welch's t-tests,
# conducted both for each individual year and for the
# entire sample period (2015-2024).


# Load returns and conditional variances for the
# three single-category GMV portfolio configurations
results <- load_gmv_results(years, univ_model)

#### Compute portfolio performance measures

# Risk aversion coefficient:
# gamma = 5: baseline analysis
# gamma = 4 or 6: robustness analysis
gamma <- 5

# Number of trading days used for annualization
trading_days <- 252

# Compute performance measures for each year and
# each single-category GMV portfolio configuration

performance <- lapply(results, function(res) {

  list(

    Low = compute_performance(
      res$ret_gmv_low,
      res$var_gmv_low,
      gamma,
      trading_days
    ),

    Medium = compute_performance(
      res$ret_gmv_medium,
      res$var_gmv_medium,
      gamma,
      trading_days
    ),

    High = compute_performance(
      res$ret_gmv_high,
      res$var_gmv_high,
      gamma,
      trading_days
    )

  )

})


#### Pairwise comparisons of portfolio performance

# Average annualized variance
t_tab_var <- pairwise_t_tests(
  performance, measure = "variance"
)

# Annualized mean-variance utility
t_tab_utility <- pairwise_t_tests(
  performance, measure = "utility"
)

# Annualized Sharpe ratio
t_tab_sharpe_ratio <- pairwise_t_tests(
  performance, measure = "sharpe_ratio"
)

############################################################
#### Table 2: GMV evaluation - Performance comparison
############################################################

table_2 <- rbind(
  "Panel A: Variance" = rep("", ncol(t_tab_var)),
  t_tab_var,
  "Panel B: Utility" = rep("", ncol(t_tab_utility)),
  t_tab_utility,
  "Panel C: Sharpe ratio" = rep("", ncol(t_tab_sharpe_ratio)),
  t_tab_sharpe_ratio
)

# Rename ESG categories for presentation purposes
rownames(table_2) <- gsub("Low", "Leader", rownames(table_2))
rownames(table_2) <- gsub("Medium", "Average", rownames(table_2))
rownames(table_2) <- gsub("High", "Laggard", rownames(table_2))

table_2

#### Save Table 2

save(
  table_2,
  years,
  univ_model,
  gamma,
  trading_days,
  file = file.path(
    "Results",
    paste0(
      "Table_2_", min(years), "-", max(years),
      ".RData"
    )
  )
)


############################################################
#### RQ3: Stochastic dominance analysis
############################################################

# Compare the distributions of portfolio performance
# across the three single-category GMV configurations:
# Leader-only, Average-only, and Laggard-only.
#
# First-order (FO) and second-order (SO) stochastic
# dominance tests are conducted for each individual year
# and for the entire sample period (2015-2024).


#### Stochastic dominance test settings

# Significance level
alpha <- 0.05

# Bin size parameter for the stochastic dominance tests
bins_size <- 0.5

# Random seed for the stochastic dominance tests
useed <- 1

# Number of portfolios selected for the full-period analysis
n_overall <- 10000

# Random seed for full-period portfolio sampling
sampling_seed <- 123


############################################################
#### Table 3: GMV evaluation - Stochastic dominance
############################################################

# Perform stochastic dominance tests separately for each
# year and for the pooled full-period sample

sd_volatility <- pairwise_stochastic_dominance(
  performance,
  bins_size = bins_size,
  useed = useed,
  n_overall = n_overall,
  sampling_seed = sampling_seed
)


############################################################
#### Table 3: GMV evaluation - Stochastic dominance
############################################################

#### Panel A: First-Order Stochastic Dominance

tab_fo <- sd_volatility$tab_fo

colnames(tab_fo)[colnames(tab_fo) == "Full"] <- "Overall"

rownames(tab_fo) <- gsub("Low", "Leader", rownames(tab_fo))
rownames(tab_fo) <- gsub("Medium", "Average", rownames(tab_fo))
rownames(tab_fo) <- gsub("High", "Laggard", rownames(tab_fo))



#### Panel B: Second-Order Stochastic Dominance

tab_so <- sd_volatility$tab_so

colnames(tab_so)[colnames(tab_so) == "Full"] <- "Overall"

rownames(tab_so) <- gsub("Low", "Leader", rownames(tab_so))
rownames(tab_so) <- gsub("Medium", "Average", rownames(tab_so))
rownames(tab_so) <- gsub("High", "Laggard", rownames(tab_so))

round(tab_fo, 2)
round(tab_so, 2)


#### Combine panels

table_3 <- rbind(
  "Panel A: First-Order Stochastic Dominance" = rep("", ncol(tab_fo)),
  round(tab_fo, 2),
  "Panel B: Second-Order Stochastic Dominance" = rep("", ncol(tab_so)),
  round(tab_so, 2)
)

table_3


#### Save Table 3

save(
  table_3,
  tab_fo,
  tab_so,
  years,
  univ_model,
  alpha,
  bins_size,
  useed,
  n_overall,
  sampling_seed,
  file = file.path(
    "Results",
    paste0(
      "Table_3_", min(years), "-", max(years),
      ".RData"
    )
  )
)

############################################################
#### Figure 2: Empirical CDF of the single-category
#### ESG portfolios - Year 2020
############################################################

plot_ecdf_volatility(
  performance,
  year = 2020,
  univ_model = univ_model
)


############################################################
#### Figure 3: Empirical CDF of the single-category
#### ESG portfolios - Year 2024
############################################################

plot_ecdf_volatility(
  performance,
  year = 2024,
  univ_model = univ_model
)

############################################################
#### Robustness analysis
############################################################

# Reference years
years <- 2015:2024

# Number of trading days used for annualization
trading_days <- 252

# Set the random seed for reproducibility
set.seed(123)

# Number of portfolio simulations per year
# for the robustness analysis
n_sim <- 5000

# Number of assets in each portfolio
n_assets <- 15

# Maximum number of cDCC estimation attempts
max_iter <- 10

# Univariate conditional variance specification
univ_model <- "gjrGARCH"

############################################################
#### Table 4: Single-category ESG-based GMV evaluation:
#### Robustness analysis
############################################################

#### Alternative values of the risk-aversion parameter

# Load baseline sGARCH results
results <- load_gmv_results(
  years,
  univ_model = "sGARCH"
)


#### Panel A: Utility (gamma = 4)

gamma <- 4

performance_gamma4 <- lapply(results, function(res) {

  list(
    Low = compute_performance(
      res$ret_gmv_low, res$var_gmv_low,
      gamma, trading_days
    ),
    Medium = compute_performance(
      res$ret_gmv_medium, res$var_gmv_medium,
      gamma, trading_days
    ),
    High = compute_performance(
      res$ret_gmv_high, res$var_gmv_high,
      gamma, trading_days
    )
  )

})

t_tab_utility_gamma4 <- pairwise_t_tests(
  performance_gamma4,
  measure = "utility"
)

t_tab_utility_gamma4


#### Panel B: Utility (gamma = 6)

gamma <- 6

performance_gamma6 <- lapply(results, function(res) {

  list(
    Low = compute_performance(
      res$ret_gmv_low, res$var_gmv_low,
      gamma, trading_days
    ),
    Medium = compute_performance(
      res$ret_gmv_medium, res$var_gmv_medium,
      gamma, trading_days
    ),
    High = compute_performance(
      res$ret_gmv_high, res$var_gmv_high,
      gamma, trading_days
    )
  )

})

t_tab_utility_gamma6 <- pairwise_t_tests(
  performance_gamma6,
  measure = "utility"
)

t_tab_utility_gamma6

############################################################
#### Robustness analysis: GJR-GARCH specification
############################################################

# Reference year
year <- 2015

# Load the previously downloaded annual asset price data
load(
  file.path("Data", paste0("russell_assets_", year, ".RData"))
)

# Retain assets with at least 251 observations
len <- sapply(assets, nrow)

keep <- len >= 251

assets <- assets[keep]
tickers <- tickers[keep]
db_unique <- db_unique[keep, ]

# Compute daily log returns for the reference year
r_t <- vector("list", length(assets))

for (i in seq_along(assets)) {
  r_t[[i]] <- makeReturns(assets[[i]][, 6])[as.character(year)]
}

names(r_t) <- tickers

# Prepare the ESG classification database
db <- db_unique
colnames(db)[1] <- "Tick"


#### Initialization of output objects

# Portfolio naming convention:
# Full   = Fully Balanced (5 assets from each ESG category)
# Low    = ESG Leader  (AA, AAA)
# Medium = ESG Average (BB, BBB, A)
# High   = ESG Laggard (CCC, B)
#
# Low, Medium, and High refer to ESG risk levels.
# The original naming convention is retained for compatibility
# with the subsequent analysis scripts.

# Aggregated ESG weights for the Fully Balanced portfolio
opt_weights_gmv_full <- vector("list", n_sim)

# Daily GMV portfolio weights
weights_gmv_full   <- vector("list", n_sim)
weights_gmv_low    <- vector("list", n_sim)
weights_gmv_medium <- vector("list", n_sim)
weights_gmv_high   <- vector("list", n_sim)

# Daily GMV portfolio returns
ret_gmv_full   <- vector("list", n_sim)
ret_gmv_low    <- vector("list", n_sim)
ret_gmv_medium <- vector("list", n_sim)
ret_gmv_high   <- vector("list", n_sim)

# Daily GMV portfolio conditional variances
var_gmv_full   <- vector("list", n_sim)
var_gmv_low    <- vector("list", n_sim)
var_gmv_medium <- vector("list", n_sim)
var_gmv_high   <- vector("list", n_sim)

#### Output file

# Create the output directory if it does not exist
dir.create("Results", showWarnings = FALSE)

# Define the output filename according to the reference year
# and the univariate conditional variance specification

filename <- file.path(
  "Results",
  paste0("est_", univ_model, "_", year, ".RData")
)


############################################################
#### Main simulation loop
############################################################

Start <- Sys.time()

for (i in seq_len(n_sim)) {

  # Randomly select assets for the four portfolio configurations
  selected <- sample_tickers(db, n_assets)

  # Estimate the cDCC model for each portfolio configuration
  est_full <- estimate_cdcc(
    r_t, db, selected$full, "full",
    n_assets, max_iter, univ_model
  )

  est_low <- estimate_cdcc(
    r_t, db, selected$low, "low",
    n_assets, max_iter, univ_model
  )

  est_medium <- estimate_cdcc(
    r_t, db, selected$medium, "medium",
    n_assets, max_iter, univ_model
  )

  est_high <- estimate_cdcc(
    r_t, db, selected$high, "high",
    n_assets, max_iter, univ_model
  )


  # Compute the GMV portfolios
  gmv_full <- compute_gmv(
    est_full$H_t, est_full$RET, est_full$tickers
  )

  gmv_low <- compute_gmv(
    est_low$H_t, est_low$RET, est_low$tickers
  )

  gmv_medium <- compute_gmv(
    est_medium$H_t, est_medium$RET, est_medium$tickers
  )

  gmv_high <- compute_gmv(
    est_high$H_t, est_high$RET, est_high$tickers
  )


  # Aggregate the optimal weights by ESG category
  # for the Fully Balanced portfolio
  opt_weights_gmv_full[[i]] <- aggregate_weights(gmv_full$weights)


  # Store daily optimal portfolio weights
  weights_gmv_full[[i]]   <- gmv_full$weights
  weights_gmv_low[[i]]    <- gmv_low$weights
  weights_gmv_medium[[i]] <- gmv_medium$weights
  weights_gmv_high[[i]]   <- gmv_high$weights


  # Store daily portfolio returns
  ret_gmv_full[[i]]   <- gmv_full$returns
  ret_gmv_low[[i]]    <- gmv_low$returns
  ret_gmv_medium[[i]] <- gmv_medium$returns
  ret_gmv_high[[i]]   <- gmv_high$returns


  # Store daily conditional portfolio variances
  var_gmv_full[[i]]   <- gmv_full$variance
  var_gmv_low[[i]]    <- gmv_low$variance
  var_gmv_medium[[i]] <- gmv_medium$variance
  var_gmv_high[[i]]   <- gmv_high$variance

  # Display simulation progress
  elapsed <- as.numeric(
    difftime(Sys.time(), Start, units = "secs")
  )

  cat(sprintf(
    "Year: %d | Model: %s | Simulation: %d/%d (%.2f%%) | Elapsed: %.2f min\n",
    year,
    univ_model,
    i,
    n_sim,
    100 * i / n_sim,
    elapsed / 60
  ))

  flush.console()


  # Save intermediate results every 50 simulations
  # and at the end of the simulation loop
  if (i %% 50 == 0 || i == n_sim) {

    save(
      i,
      opt_weights_gmv_full,

      ret_gmv_full, var_gmv_full,
      ret_gmv_low, var_gmv_low,
      ret_gmv_medium, var_gmv_medium,
      ret_gmv_high, var_gmv_high,

      weights_gmv_full,
      weights_gmv_low,
      weights_gmv_medium,
      weights_gmv_high,

      file = filename
    )

  }

}

# Report the total computation time

End <- Sys.time() - Start
End

############################################################
#### IMPORTANT: Repeat the annual robustness analysis
############################################################

# Before proceeding with the following sections, repeat the
# data preparation and GJR-GARCH portfolio simulations
# for each year from 2015 to 2024.
#
# The subsequent robustness analyses require the annual
# GJR-GARCH simulation results to be available in the
# "Results" folder.

############################################################
#### Table 4: Robustness analysis
#### Panels C and E: GJR-GARCH - Gross returns
############################################################

# Reference years
years <- 2015:2024

# Univariate conditional variance specification
univ_model <- "gjrGARCH"

# Risk aversion coefficient
gamma <- 5

# Number of trading days used for annualization
trading_days <- 252

# Load GJR-GARCH simulation results
results_gjr <- load_gmv_results(years, univ_model)

# Compute portfolio performance measures
performance_gjr <- lapply(results_gjr, function(res) {

  list(

    Low = compute_performance(
      res$ret_gmv_low, res$var_gmv_low,
      gamma, trading_days
    ),

    Medium = compute_performance(
      res$ret_gmv_medium, res$var_gmv_medium,
      gamma, trading_days
    ),

    High = compute_performance(
      res$ret_gmv_high, res$var_gmv_high,
      gamma, trading_days
    )

  )

})


#### Panel C: Utility - GJR-GARCH (Gross returns)

t_tab_utility_gjr_gross <- pairwise_t_tests(
  performance_gjr,
  measure = "utility"
)

t_tab_utility_gjr_gross


#### Panel E: Sharpe ratio - GJR-GARCH (Gross returns)

t_tab_sharpe_gjr_gross <- pairwise_t_tests(
  performance_gjr,
  measure = "sharpe_ratio"
)

t_tab_sharpe_gjr_gross

############################################################
#### Table 4: Robustness analysis
#### Panels D and F: GJR-GARCH - Net returns
############################################################

# Reference years
years <- 2015:2024

# Univariate conditional variance specification
univ_model <- "gjrGARCH"

# Risk aversion coefficient
gamma <- 5

# Number of trading days used for annualization
trading_days <- 252

# Proportional transaction cost rate (10 basis points)
cost <- 0.001

# Load net portfolio returns and conditional variances
results_gjr_net <- vector("list", length(years))

for (j in seq_along(years)) {

  results_gjr_net[[j]] <- load_gmv_net_results(
    year = years[j],
    univ_model = univ_model,
    cost = cost
  )

  message(
    "Net portfolio returns computed for year: ",
    years[j]
  )

}

names(results_gjr_net) <- as.character(years)


# Compute portfolio performance based on net returns
performance_gjr_net <- lapply(results_gjr_net, function(res) {

  list(
    Low = compute_performance(
      res$ret_gmv_low, res$var_gmv_low,
      gamma, trading_days
    ),

    Medium = compute_performance(
      res$ret_gmv_medium, res$var_gmv_medium,
      gamma, trading_days
    ),

    High = compute_performance(
      res$ret_gmv_high, res$var_gmv_high,
      gamma, trading_days
    )
  )

})


#### Panel D: Utility - GJR-GARCH (Net returns)

t_tab_utility_gjr_net <- pairwise_t_tests(
  performance_gjr_net,
  measure = "utility"
)

t_tab_utility_gjr_net


#### Panel F: Sharpe ratio - GJR-GARCH (Net returns)

t_tab_sharpe_gjr_net <- pairwise_t_tests(
  performance_gjr_net,
  measure = "sharpe_ratio"
)

t_tab_sharpe_gjr_net


############################################################
#### Full Table 4
############################################################

table_4 <- rbind(

  "Panel A: Utility (gamma = 4)" =
    rep("", ncol(t_tab_utility_gamma4)),
  t_tab_utility_gamma4,

  "Panel B: Utility (gamma = 6)" =
    rep("", ncol(t_tab_utility_gamma6)),
  t_tab_utility_gamma6,

  "Panel C: Utility - GJR-GARCH (Gross returns)" =
    rep("", ncol(t_tab_utility_gjr_gross)),
  t_tab_utility_gjr_gross,

  "Panel D: Utility - GJR-GARCH (Net returns)" =
    rep("", ncol(t_tab_utility_gjr_net)),
  t_tab_utility_gjr_net,

  "Panel E: Sharpe ratio - GJR-GARCH (Gross returns)" =
    rep("", ncol(t_tab_sharpe_gjr_gross)),
  t_tab_sharpe_gjr_gross,

  "Panel F: Sharpe ratio - GJR-GARCH (Net returns)" =
    rep("", ncol(t_tab_sharpe_gjr_net)),
  t_tab_sharpe_gjr_net

)


rownames(table_4) <- gsub("Low", "Leader", rownames(table_4))
rownames(table_4) <- gsub("Medium", "Average", rownames(table_4))
rownames(table_4) <- gsub("High", "Laggard", rownames(table_4))

table_4


#### Save Table 4

save(
  table_4,
  years,
  cost,
  trading_days,
  file = file.path(
    "Results",
    paste0(
      "Table_4_", min(years), "-", max(years),
      ".RData"
    )
  )
)

############################################################
#### Figure 4: Dominance of ESG portfolio weights
#### Robustness analysis - GJR-GARCH specification
############################################################

# Reference years
years <- 2015:2024

# Univariate conditional variance specification
univ_model <- "gjrGARCH"

# Significance level
alpha <- 0.05

# Initialize the list of annual classification results
labels_list <- vector("list", length(years))

############################################################
#### Classification of ESG portfolio weights
############################################################

for (j in seq_along(years)) {

  year <- years[j]

  # Load annual GJR-GARCH simulation results
  env <- new.env()

  load(
    file.path(
      "Results",
      paste0("est_", univ_model, "_", year, ".RData")
    ),
    envir = env
  )

  # Retain completed simulations only
  opt_weights_list <- env$opt_weights_gmv_full[seq_len(env$i)]

  # Initialize the classification vector
  labels <- character(length(opt_weights_list))

  for (i in seq_along(opt_weights_list)) {

    mat <- opt_weights_list[[i]]

    # Extract daily portfolio weights by ESG category
    x1 <- mat[, "Low"]     # Leader
    x2 <- mat[, "Medium"]  # Average
    x3 <- mat[, "High"]    # Laggard

    # Pairwise comparison: Leader vs Average
    reg_l_m <- lm(x1 - x2 ~ 1)
    test_l_m <- coeftest(reg_l_m, vcov. = vcovHAC)

    beta_l_m <- test_l_m[1, 1]
    pval_l_m <- test_l_m[1, 4]

    # Pairwise comparison: Leader vs Laggard
    reg_l_h <- lm(x1 - x3 ~ 1)
    test_l_h <- coeftest(reg_l_h, vcov. = vcovHAC)

    beta_l_h <- test_l_h[1, 1]
    pval_l_h <- test_l_h[1, 4]

    # Pairwise comparison: Average vs Laggard
    reg_m_h <- lm(x2 - x3 ~ 1)
    test_m_h <- coeftest(reg_m_h, vcov. = vcovHAC)

    beta_m_h <- test_m_h[1, 1]
    pval_m_h <- test_m_h[1, 4]

    # Classify each portfolio according to the dominant ESG group

    if (pval_l_m < alpha && beta_l_m > 0 &&
        pval_l_h < alpha && beta_l_h > 0) {

      labels[i] <- "Leader > others"

    } else if (pval_l_m < alpha && beta_l_m < 0 &&
               pval_m_h < alpha && beta_m_h > 0) {

      labels[i] <- "Average > others"

    } else if (pval_l_h < alpha && beta_l_h < 0 &&
               pval_m_h < alpha && beta_m_h < 0) {

      labels[i] <- "Laggard > others"

    } else {

      labels[i] <- "No dominance"

    }

    # Display progress
    if (i %% 500 == 0 || i == length(opt_weights_list)) {

      cat(sprintf(
        "RQ1 | Robustness | Year: %d | Portfolio: %d/%d\n",
        year,
        i,
        length(opt_weights_list)
      ))

      flush.console()

    }

  }

  # Store annual classification results
  labels_list[[j]] <- labels

  # Save annual classification results
  save(
    labels,
    file = file.path(
      "Results",
      paste0("labels_weights_", univ_model, "_", year, ".RData")
    )
  )

}

names(labels_list) <- as.character(years)


############################################################
#### Compute annual percentage frequencies
############################################################

# Define category ordering
desired_order <- c(
  "Leader > others",
  "Average > others",
  "Laggard > others",
  "No dominance"
)

# Define colors
cols <- c(
  "Leader > others"  = "green",
  "Average > others" = "gold",
  "Laggard > others" = "red3",
  "No dominance"     = "white"
)

# Compute annual percentage frequencies
perc_mat <- sapply(labels_list, function(x) {

  prop.table(
    table(factor(x, levels = desired_order))
  ) * 100

})

# Compute average percentages across years
mean_col <- rowMeans(perc_mat, na.rm = TRUE)

# Add the full-period average
perc_mat <- cbind(perc_mat, mean_col)

colnames(perc_mat)[ncol(perc_mat)] <- paste0(
  min(years), "-", max(years)
)

# Display percentage frequencies
round(perc_mat, 2)


############################################################
#### Figure 4: Graphical representation
############################################################

# Create the output directory if it does not exist
dir.create("Figures", showWarnings = FALSE)

# Define the output filename
filename <- file.path(
  "Figures",
  paste0("dominance_", univ_model, ".pdf")
)

# Save the stacked barplot
pdf(
  file = filename,
  width = 16,
  height = 9
)

# Increase the right margin to accommodate the legend
par(mar = c(5, 5, 4, 9))
par(xpd = NA)

# Stacked barplot
bp <- barplot(
  perc_mat,
  beside = FALSE,
  col = cols[rownames(perc_mat)],
  border = "black",
  ylim = c(0, 100),
  ylab = "Percentage (%)",
  xlab = "Year",
  main = "",
  las = 1
)

# Add percentage labels within each bar
for (j in seq_len(ncol(perc_mat))) {

  cum_height <- 0

  for (i in seq_len(nrow(perc_mat))) {

    value <- perc_mat[i, j]

    # Display labels only for percentages of at least 3%
    if (value >= 3) {

      text(
        x = bp[j],
        y = cum_height + value / 2,
        labels = sprintf("%.1f%%", value),
        cex = 0.75
      )

    }

    cum_height <- cum_height + value

  }

}

# Add the legend outside the plotting area
legend(
  "right",
  inset = c(-0.1, 0),
  legend = desired_order,
  fill = cols[desired_order],
  bty = "n",
  cex = 0.9
)

invisible(dev.off())

message("Figure saved: ", filename)


################################# 
################################# END
################################# 





