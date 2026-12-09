############################################################
# Auxiliary functions for the replication of the analysis
############################################################


#### Random portfolio selection

# Randomly select assets from the three ESG groups.
# The order of the sampling operations follows the
# original simulation procedure.

sample_tickers <- function(db, n_assets = 15) {

  n_group <- n_assets / 3

  low_tickers <- sample(
    db$Tick[db$ESG_grouped == "Leader"],
    n_group, replace = FALSE
  )

  low_tickers_15 <- sample(
    db$Tick[db$ESG_grouped == "Leader"],
    n_assets, replace = FALSE
  )

  medium_tickers <- sample(
    db$Tick[db$ESG_grouped == "Average"],
    n_group, replace = FALSE
  )

  medium_tickers_15 <- sample(
    db$Tick[db$ESG_grouped == "Average"],
    n_assets, replace = FALSE
  )

  high_tickers <- sample(
    db$Tick[db$ESG_grouped == "Laggard"],
    n_group, replace = FALSE
  )

  high_tickers_15 <- sample(
    db$Tick[db$ESG_grouped == "Laggard"],
    n_assets, replace = FALSE
  )

  return(list(
    full = c(low_tickers, medium_tickers, high_tickers),
    low = low_tickers_15,
    medium = medium_tickers_15,
    high = high_tickers_15
  ))

}


#### Preparation of daily returns

# Construct the matrix of daily returns.
# Missing returns are replaced by the cross-sectional
# average of the available returns on the same day.

prepare_returns <- function(r_t, tickers) {

  returns_xts <- do.call(cbind, r_t[tickers])

  dates_rt <- zoo::index(returns_xts)

  RET <- zoo::coredata(returns_xts)

  colnames(RET) <- tickers

  # Replace missing values with daily cross-sectional means
  if (anyNA(RET)) {

    daily_means <- rowMeans(RET, na.rm = TRUE)

    missing_idx <- which(is.na(RET), arr.ind = TRUE)

    RET[missing_idx] <- daily_means[missing_idx[, 1]]

  }

  # Check whether missing or non-finite values remain
  if (any(!is.finite(RET))) {
    stop("Non-finite returns remain after imputation.")
  }

  # Convert the return matrix into a list of xts objects
  returns_list <- lapply(seq_along(tickers), function(j) {

    out <- xts::xts(RET[, j], order.by = dates_rt)

    colnames(out) <- tickers[j]

    return(out)

  })

  names(returns_list) <- tickers

  return(list(
    returns_list = returns_list,
    returns_matrix = RET,
    dates = dates_rt
  ))

}


#### cDCC model estimation

# Estimate the cDCC model under Gaussian innovations.
# The univariate conditional variance specification is:
# "sGARCH"   : baseline analysis (GARCH(1,1))
# "gjrGARCH" : robustness analysis (GJR-GARCH(1,1))
#
# If estimation fails, randomly select a new portfolio
# with the same ESG composition.

estimate_cdcc <- function(r_t, db, tickers,
                          portfolio_type,
                          n_assets = 15,
                          max_iter = 10,
                          univ_model = "sGARCH") {

  for (iter in seq_len(max_iter)) {

    # Select new assets if the previous attempt failed
    if (iter > 1) {

      if (portfolio_type == "full") {

        tickers <- c(
          sample(db$Tick[db$ESG_grouped == "Leader"],
                 n_assets / 3, replace = FALSE),
          sample(db$Tick[db$ESG_grouped == "Average"],
                 n_assets / 3, replace = FALSE),
          sample(db$Tick[db$ESG_grouped == "Laggard"],
                 n_assets / 3, replace = FALSE)
        )

      } else {

        ESG_category <- switch(
          portfolio_type,
          low = "Leader",
          medium = "Average",
          high = "Laggard"
        )

        tickers <- sample(
          db$Tick[db$ESG_grouped == ESG_category],
          n_assets, replace = FALSE
        )

      }

    }

    
 # Prepare the returns and estimate the cDCC model
    fit_try <- try({

      prepared <- prepare_returns(r_t, tickers)

      # Suppress informational output from dcc_fit
      invisible(capture.output(
        fit <- suppressMessages(
          dccmidas::dcc_fit(
            prepared$returns_list,
            univ_model = univ_model,
            distribution = "norm",
            corr_model = "cDCC"
          )
        )
      ))

      fit

    }, silent = TRUE)

    # Return the results if estimation is successful
    if (!inherits(fit_try, "try-error")) {

      return(list(
        H_t = fit_try$H_t,
        RET = prepared$returns_matrix,
        tickers = tickers,
        dates = prepared$dates
      ))

    }

    # Report estimation failures
    message("cDCC estimation failed: ",
            portfolio_type, " (attempt ", iter, ")")

    message("Error: ", as.character(fit_try))

  }

  stop("cDCC estimation failed after ", max_iter,
       " attempts for portfolio: ", portfolio_type)

}


#### Global Minimum Variance portfolio

# Compute daily GMV portfolio weights, returns,
# and conditional variances.

compute_gmv <- function(COV, RET, tickers) {

  TT <- dim(COV)[3]
  k <- dim(COV)[1]

  # Check the consistency of the input dimensions
  stopifnot(
    nrow(RET) == TT,
    ncol(RET) == k,
    length(tickers) == k,
    identical(colnames(RET), tickers)
  )

  # Initialize the output objects
  opt_weights <- matrix(0, nrow = TT, ncol = k)
  var_gmv <- numeric(TT)

  # Compute daily optimal weights and portfolio variances
  for (tt in seq_len(TT)) {

    H_t_day <- COV[, , tt]

    opt_weights[tt, ] <- RiskPortfolios::optimalPortfolio(
      H_t_day,
      control = list(type = "minvol")
    )

    w_t <- opt_weights[tt, ]

    var_gmv[tt] <- as.numeric(
      t(w_t) %*% H_t_day %*% w_t
    )

  }

  # Assign ticker symbols to the portfolio weights
  colnames(opt_weights) <- tickers

  # Compute daily portfolio returns
  ret_gmv <- rowSums(opt_weights * RET)

  return(list(
    weights = opt_weights,
    returns = ret_gmv,
    variance = var_gmv
  ))

}


#### Aggregation of portfolio weights

# Aggregate daily optimal portfolio weights by ESG category
# for the Fully Balanced (FB) GMV portfolio.
# Assets are ordered as follows: Leader, Average, and Laggard.

aggregate_weights <- function(weights) {

  # Number of assets in each ESG category
  n_group <- ncol(weights) / 3

  # Aggregate portfolio weights within each ESG category
  opt_weights_sub <- cbind(
    Low = rowSums(
      weights[, seq_len(n_group), drop = FALSE]
    ),
    Medium = rowSums(
      weights[, n_group + seq_len(n_group), drop = FALSE]
    ),
    High = rowSums(
      weights[, 2 * n_group + seq_len(n_group), drop = FALSE]
    )
  )

  return(opt_weights_sub)

}

############################################################
#### Load annual GMV portfolio simulation results
############################################################

############################################################
#### Load annual GMV portfolio simulation results
############################################################

load_gmv_results <- function(years = 2015:2024,
                             univ_model = "sGARCH",
                             results_dir = "Results") {

  results <- lapply(years, function(y) {

    # Define the input file
    filename <- file.path(
      results_dir,
      paste0("est_", univ_model, "_", y, ".RData")
    )

    # Load annual results into a separate environment
    env <- new.env()
    load(filename, envir = env)

    # Select completed simulations only
    idx <- seq_len(env$i)

    # Extract returns and conditional variances
    # for the three single-category GMV portfolios
    list(
      ret_gmv_low    = env$ret_gmv_low[idx],
      ret_gmv_medium = env$ret_gmv_medium[idx],
      ret_gmv_high   = env$ret_gmv_high[idx],
      var_gmv_low    = env$var_gmv_low[idx],
      var_gmv_medium = env$var_gmv_medium[idx],
      var_gmv_high   = env$var_gmv_high[idx]
    )

  })

  # Assign year labels
  names(results) <- as.character(years)

  return(results)

}

############################################################
#### Compute portfolio performance measures
############################################################

compute_performance <- function(RET, VAR, gamma = 5,
                                trading_days = 252) {

  # Number of simulated portfolios
  B <- length(RET)

  # Initialize performance vectors
  variance <- numeric(B)
  volatility <- numeric(B)
  utility <- numeric(B)
  sharpe_ratio <- numeric(B)

  for (b in seq_len(B)) {

    # Annualized mean return
    ret <- trading_days * mean(RET[[b]])

    # Annualized mean conditional variance
    variance[b] <- trading_days * mean(VAR[[b]])

    # Average annualized volatility (in percentage terms)
    volatility[b] <- mean(sqrt(VAR[[b]])) *
                     sqrt(trading_days) * 100

    # Annualized mean-variance utility
    utility[b] <- ret - 0.5 * gamma * variance[b]

    # Annualized Sharpe ratio (zero risk-free rate)
    sharpe_ratio[b] <- ret / sqrt(variance[b])

  }

  return(list(
    variance = variance,
    volatility = volatility,
    utility = utility,
    sharpe_ratio = sharpe_ratio
  ))

}

############################################################
#### Convert p-values into significance stars
############################################################

p_to_stars <- function(p) {

  if (p < 0.01) "***"
  else if (p < 0.05) "**"
  else if (p < 0.10) "*"
  else ""

}

############################################################
#### Pairwise comparisons of portfolio performance
############################################################

pairwise_t_tests <- function(performance, measure) {

  # Extract reference years
  years <- names(performance)

  # Define pairwise comparisons
  pairs <- list(
    "Low vs Medium"  = c("Low", "Medium"),
    "Low vs High"    = c("Low", "High"),
    "Medium vs High" = c("Medium", "High")
  )

  # Initialize the results table
  t_tab <- matrix(
    "",
    nrow = length(pairs),
    ncol = length(years) + 1,
    dimnames = list(
      names(pairs),
      c(years, "Overall")
    )
  )


  # Year-by-year pairwise comparisons
  for (y in years) {

    for (r in seq_along(pairs)) {

      g1 <- pairs[[r]][1]
      g2 <- pairs[[r]][2]

      x <- performance[[y]][[g1]][[measure]]
      y_values <- performance[[y]][[g2]][[measure]]

      # Welch's two-sample t-test
      tt <- t.test(x, y_values)

      t_tab[r, y] <- paste0(
        round(unname(tt$statistic), 2),
        p_to_stars(tt$p.value)
      )

    }

  }


  # Pairwise comparisons over the entire sample period
  for (r in seq_along(pairs)) {

    g1 <- pairs[[r]][1]
    g2 <- pairs[[r]][2]

    # Pool simulated portfolios across years
    x <- unlist(lapply(performance, function(res) {
      res[[g1]][[measure]]
    }))

    y_values <- unlist(lapply(performance, function(res) {
      res[[g2]][[measure]]
    }))

    # Welch's two-sample t-test
    tt <- t.test(x, y_values)

    t_tab[r, "Overall"] <- paste0(
      round(unname(tt$statistic), 2),
      p_to_stars(tt$p.value)
    )

  }

  return(t_tab)

}


############################################################
#### First-order stochastic dominance
############################################################

get_fo_two_sides <- function(x, y, bins_size = 0.5,
                             useed = 1) {

  # Perform first-order stochastic dominance tests
  # in both directions
  out <- fo_stodom(
    data_1 = x,
    data_2 = y,
    useed = useed,
    bins_size = bins_size
  )

  # Extract the test results
  tab <- as.data.frame(out[[1]])

  # Extract p-values for both directions
  p_ab <- tab$pvalue[tab$FO == "FO_a_vs_b"]
  p_ba <- tab$pvalue[tab$FO == "FO_b_vs_a"]

  return(list(
    p_ab = p_ab,
    p_ba = p_ba
  ))

}


############################################################
#### Second-order stochastic dominance
############################################################

get_so_two_sides <- function(x, y, bins_size = 0.5,
                             useed = 1) {

  # Perform second-order stochastic dominance tests
  # in both directions
  out <- so_stodom(
    data_1 = x,
    data_2 = y,
    useed = useed,
    bins_size = bins_size
  )

  # Extract the test results
  tab <- as.data.frame(out[[1]])

  # Extract p-values for both directions
  p_ab <- tab$pvalue[tab$SO == "SO_a_vs_b"]
  p_ba <- tab$pvalue[tab$SO == "SO_b_vs_a"]

  return(list(
    p_ab = p_ab,
    p_ba = p_ba
  ))

}

############################################################
#### Pairwise stochastic dominance tests
############################################################

pairwise_stochastic_dominance <- function(
    performance,
    bins_size = 0.5,
    useed = 1,
    n_overall = 10000,
    sampling_seed = 123) {

  # Define pairwise comparisons
  pairs <- list(
    c("Low", "Medium"),
    c("Low", "High"),
    c("Medium", "High")
  )

  # Define table rows
  rows <- c(
    "Low > Medium",
    "Medium > Low",
    "Low > High",
    "High > Low",
    "Medium > High",
    "High > Medium"
  )

  # Extract annualized portfolio volatilities
  groups <- lapply(performance, function(res) {
    list(
      Low = res$Low$volatility,
      Medium = res$Medium$volatility,
      High = res$High$volatility
    )
  })

  # Pool portfolio volatilities across years
  pooled <- lapply(c("Low", "Medium", "High"), function(g) {
    unlist(lapply(groups, function(res) res[[g]]))
  })

  names(pooled) <- c("Low", "Medium", "High")

  # Random sampling for the full-period analysis
  set.seed(sampling_seed)

  idx <- sample(
    seq_along(pooled$Low),
    size = min(n_overall, length(pooled$Low)),
    replace = FALSE
  )

  groups[["Full"]] <- lapply(pooled, function(x) x[idx])

  # Initialize result matrices
  tab_fo <- matrix(
    NA_real_,
    nrow = length(rows),
    ncol = length(groups),
    dimnames = list(rows, names(groups))
  )

  tab_so <- tab_fo

  # Initialize progress counter
  Start <- Sys.time()
  counter <- 0
  n_total <- length(groups) * length(pairs)

  # Loop over periods
  for (period in names(groups)) {

    # Loop over pairwise comparisons
    for (pair in pairs) {

      g1 <- pair[1]
      g2 <- pair[2]

      # Lower volatility is preferred
      x <- -groups[[period]][[g1]]
      y <- -groups[[period]][[g2]]

      # First-order stochastic dominance
      invisible(capture.output(
        fo <- get_fo_two_sides(
          x, y,
          bins_size = bins_size,
          useed = useed
        )
      ))

      # Second-order stochastic dominance
      invisible(capture.output(
        so <- get_so_two_sides(
          x, y,
          bins_size = bins_size,
          useed = useed
        )
      ))

      # Store p-values
      row_ab <- paste(g1, ">", g2)
      row_ba <- paste(g2, ">", g1)

      tab_fo[row_ab, period] <- fo$p_ab
      tab_fo[row_ba, period] <- fo$p_ba

      tab_so[row_ab, period] <- so$p_ab
      tab_so[row_ba, period] <- so$p_ba

      # Display progress
      counter <- counter + 1

      elapsed <- as.numeric(
        difftime(Sys.time(), Start, units = "mins")
      )

      cat(sprintf(
        paste0(
          "Period: %s | %s vs %s | ",
          "Comparison: %d/%d (%.2f%%) | ",
          "Elapsed: %.2f min\n"
        ),
        period, g1, g2,
        counter, n_total,
        100 * counter / n_total,
        elapsed
      ))

      flush.console()
    }
  }

  return(list(
    tab_fo = tab_fo,
    tab_so = tab_so
  ))
}


############################################################
#### Empirical CDF of annualized portfolio volatility
############################################################

plot_ecdf_volatility <- function(
    performance,
    year,
    univ_model = "sGARCH",
    figures_dir = "Figures") {

  year <- as.character(year)

  # Extract annualized volatility for the selected year
  vol_low    <- performance[[year]]$Low$volatility
  vol_medium <- performance[[year]]$Medium$volatility
  vol_high   <- performance[[year]]$High$volatility


  # Define a common x-axis range across all years
  # to facilitate comparisons between figures
  x_range <- range(
    unlist(lapply(performance, function(res) {
      c(
        res$Low$volatility,
        res$Medium$volatility,
        res$High$volatility
      )
    })),
    na.rm = TRUE
  )


  # Create the output directory
  dir.create(figures_dir, showWarnings = FALSE)

  filename <- file.path(
    figures_dir,
    paste0("ecdf_", univ_model, "_", year, ".pdf")
  )


  # Generate the empirical CDF plot
  pdf(file = filename, width = 16, height = 9)

  par(mar = c(5, 5, 4, 9))

  plot(
    ecdf(vol_low),
    col = "green",
    xlim = x_range,
    lwd = 4,
    main = "",
    ylab = "Empirical CDF",
    xlab = "Annualized volatility (%)"
  )

  grid()

  lines(
    ecdf(vol_medium),
    col = "gold",
    lwd = 4
  )

  lines(
    ecdf(vol_high),
    col = "red3",
    lwd = 4
  )

  par(xpd = NA)

  legend(
    "right",
    inset = c(-0.1, 0),
    legend = c("Leader", "Average", "Laggard"),
    col = c("green", "gold", "red3"),
    lwd = 4,
    bty = "n"
  )

invisible(dev.off())

message("Figure saved: ", filename)

}


############################################################
#### Daily turnover of a single portfolio
#### Following DeMiguel et al. (2009)
############################################################

compute_turnover <- function(weights, RET) {

  TT <- nrow(weights)

  # Initialize daily portfolio turnover
  turnover <- numeric(TT)

  for (tt in seq.int(2, TT)) {

    # Pre-rebalancing portfolio weights (Eq. 18)
    weights_pre <- weights[tt - 1, ] * exp(RET[tt, ])

    weights_pre <- weights_pre / sum(weights_pre)

    # Portfolio turnover (Eq. 19)
    turnover[tt] <- sum(abs(weights[tt, ] - weights_pre))

  }

  return(turnover)

}


############################################################
#### Daily turnover across simulated portfolios
#### Following DeMiguel et al. (2009)
############################################################

compute_portfolio_turnover <- function(WEIGHTS, r_t) {

  B <- length(WEIGHTS)
  turnover <- vector("list", B)

  for (b in seq_len(B)) {

    weights <- WEIGHTS[[b]]

    prepared <- prepare_returns(r_t, colnames(weights))
    RET <- prepared$returns_matrix

    turnover[[b]] <- compute_turnover(weights, RET)

  }

  return(turnover)

}


############################################################
#### Load GMV results accounting for transaction costs
############################################################

load_gmv_net_results <- function(
    year,
    univ_model = "gjrGARCH",
    cost = 0.001) {

  # Load annual portfolio simulation results
  env <- new.env()

  load(
    file.path(
      "Results",
      paste0("est_", univ_model, "_", year, ".RData")
    ),
    envir = env
  )

  # Load annual asset price data
  load(
    file.path(
      "Data",
      paste0("russell_assets_", year, ".RData")
    )
  )

  # Retain assets with at least 251 observations
  len <- sapply(assets, nrow)
  keep <- len >= 251

  assets <- assets[keep]
  tickers <- tickers[keep]

  # Reconstruct daily asset log returns
  r_t <- vector("list", length(assets))

  for (j in seq_along(assets)) {
    r_t[[j]] <- makeReturns(assets[[j]][, 6])[as.character(year)]
  }

  names(r_t) <- tickers

  # Number of completed simulations
  B <- env$i
  idx <- seq_len(B)

  # Compute daily turnover for each ESG category
  turnover_gmv_low <- compute_portfolio_turnover(
    env$weights_gmv_low[idx], r_t
  )

  turnover_gmv_medium <- compute_portfolio_turnover(
    env$weights_gmv_medium[idx], r_t
  )

  turnover_gmv_high <- compute_portfolio_turnover(
    env$weights_gmv_high[idx], r_t
  )

  # Initialize lists of net portfolio returns
  ret_net_gmv_low    <- vector("list", B)
  ret_net_gmv_medium <- vector("list", B)
  ret_net_gmv_high   <- vector("list", B)

  # Compute net portfolio returns (Eq. 20)
  for (b in seq_len(B)) {

    ret_net_gmv_low[[b]] <- env$ret_gmv_low[[b]] -
      cost * turnover_gmv_low[[b]]

    ret_net_gmv_medium[[b]] <- env$ret_gmv_medium[[b]] -
      cost * turnover_gmv_medium[[b]]

    ret_net_gmv_high[[b]] <- env$ret_gmv_high[[b]] -
      cost * turnover_gmv_high[[b]]

  }

  # Return net portfolio returns and conditional variances
  return(list(
    ret_gmv_low = ret_net_gmv_low,
    ret_gmv_medium = ret_net_gmv_medium,
    ret_gmv_high = ret_net_gmv_high,
    var_gmv_low = env$var_gmv_low[idx],
    var_gmv_medium = env$var_gmv_medium[idx],
    var_gmv_high = env$var_gmv_high[idx]
  ))

}

