# a) Pull the daily returns for one specific year and specific ETFs, return a data frame

One_year_daily_return <- function(ETFs, year) {
  year = as.character(year)
  ETF_yearly_return <- asset_returns_cleaned_list[[year]][,ETFs]
  return(ETF_yearly_return) 
}

# b) Calculate the GMV weights based on return of the previous period

GMV_weights <- function(data){
  
  Sigma_inv1 <- solve(cov.mcd(data)$cov, tol = 1e-43) # manually set a tolerance rate
  one_n <- rep(1,ncol(data))
  GMV_weights1 <- Sigma_inv1%*%one_n/(t(one_n)%*%Sigma_inv1%*%one_n)[1]
  
  return(GMV_weights1)
}

# c) Calculate the GMV monthly weights and the daily weighted/updated return in a year

GMV_monthly_weights_and_returns <- function(ETFs, year, initial_weights) {
  
  current_yearly_return = One_year_daily_return(ETFs, year)
  
  previous_yearly_return = One_year_daily_return(ETFs, year-1)
  
  months <- unique(month(row.names(current_yearly_return)))
  
  current_weights <- initial_weights # weights for January
  weights_df <- as.data.frame(initial_weights)
  portfolio_return <- data.frame()
  
  for (month in months[1:11]) {
    
    one_year_window_data <- rbind(previous_yearly_return[month(row.names(previous_yearly_return)) > month, ],
                                  current_yearly_return[month(row.names(current_yearly_return)) <= month, ])
    
    next_month_GMV_weights = GMV_weights(one_year_window_data)
    
    weights_df <- cbind(weights_df, next_month_GMV_weights)
    
  }
  colnames(weights_df) <- c(1:12) # weights used in that month
  
  expanded_months <- month(rownames(current_yearly_return))
  # Extract the relevant columns from weights_df based on the months
  selected_weights <- t(weights_df[, expanded_months])
  # Multiply each column of current_yearly_return by the corresponding element in selected_weights
  portfolio_return <- selected_weights * current_yearly_return
  
  row.names(portfolio_return) <- row.names(current_yearly_return) 
  
  weights_and_returns = list(weights_df, portfolio_return)
  return (weights_and_returns)
}

# d) Calculate the Tangency weights based on return of the previous period

Tangency_weights <- function(data, rf = 0.00){
  Sigma_inv <- solve(cov.mcd(data)$cov, tol = 1e-43) # manually set a tolerance rate
  mu <- colMeans(data)
  riskfree_rate <- rep(rf, length(mu))
  tangency_weights <- Sigma_inv%*%(mu - riskfree_rate)/(t(rep(1,length(mu))%*%Sigma_inv%*%(mu - riskfree_rate)))[1]
  return(tangency_weights)
}

# e) Calculate the Tangency monthly weights and the daily weighted/updated return for a year

Tangency_monthly_weights_and_returns <- function(ETFs, year, initial_weights, rf = 0) {
  current_yearly_return = One_year_daily_return(ETFs, year)
  
  previous_yearly_return = One_year_daily_return(ETFs, year-1)
  
  months <- unique(month(row.names(current_yearly_return)))
  
  current_weights <- initial_weights # weights for January
  weights_df <- as.data.frame(initial_weights)
  portfolio_return <- data.frame()
  
  for (month in months[1:11]) {
    
    one_year_window_data <- rbind(previous_yearly_return[month(row.names(previous_yearly_return)) > month, ],
                                  current_yearly_return[month(row.names(current_yearly_return)) <= month, ])
    
    next_month_Tangency_weights = Tangency_weights(one_year_window_data)
    
    weights_df <- cbind(weights_df, next_month_Tangency_weights)
    
  }
  colnames(weights_df) <- c(1:12) # weights used in that month
  
  expanded_months <- month(rownames(current_yearly_return))
  # Extract the relevant columns from weights_df based on the months
  selected_weights <- t(weights_df[, expanded_months])
  # Multiply each column of current_yearly_return by the corresponding element in selected_weights
  portfolio_return <- selected_weights * current_yearly_return
  
  row.names(portfolio_return) <- row.names(current_yearly_return) 
  
  weights_and_returns = list(weights_df, portfolio_return)
  return (weights_and_returns)
}

# f) Get the portfolio weights and returns 

Get_portfolio_weights_and_returns <- function(ETFs_group = "HRHR", year, rf = 0){
  ETFs = get_top_etf(year-1)[[ETFs_group]]
  if (year == 2015){
    daily_return <- One_year_daily_return(ETFs, year-1)
  }
  else{
    previous_ETFs <- get_top_etf(year-2)[[ETFs_group]]
    difference_names <- setdiff(ETFs, previous_ETFs)
    updated_ETFs <- previous_ETFs
    updated_ETFs[!(updated_ETFs %in% ETFs)] <- difference_names
    ETFs <- updated_ETFs
    daily_return <- One_year_daily_return(ETFs, year)
  }
  
  GMV_start_weights = GMV_weights(daily_return)
  GMV <- GMV_monthly_weights_and_returns(ETFs, year, GMV_start_weights)
  GMV_monthly_weights <- GMV[[1]]
  GMV_portfolio_returns <- GMV[[2]]
  
  # Tangency
  Tangency_start_weights = Tangency_weights(daily_return)
  Tangency <- Tangency_monthly_weights_and_returns(ETFs, year, 
                                                   Tangency_start_weights, rf = rf)
  Tangency_monthly_weights <- Tangency[[1]]
  Tangency_portfolio_returns <- Tangency[[2]]
  
  weights_and_returns = list(GMV_monthly_weights, GMV_portfolio_returns, 
                             Tangency_monthly_weights, Tangency_portfolio_returns)
  return (weights_and_returns)
}



## Scoring
# 1) Prepare ETF data, combining measured data and web data

prep_etf <- function(year) {
  ETF_measures <- merge(ETF_measures_list[[as.character(year)]], web_data, by = "row.names")
  colnames(ETF_measures)[1] <- "ETF"
  
  ETF_measures <- ETF_measures[, !(names(ETF_measures) %in% c("ETF.Ticker", "Full.name","Inception", "Change.of.Annual.AUM", "Return", "WebVaR", "Expected.Shortfall", "Sharpe.Ratio", "Sortino.ratio","Omega.ratio", "Max..Drawdown", "Segment.Benchmark"))]
  row.names(ETF_measures) <- ETF_measures[,1]
  
  # Add the net cash flow to 'ETF_measures'
  net_cash_flow <- read.csv(paste0("C:/Users/",name, "/Documents/GitHub/296Project/Code/Scoring Methods/Fall 2023/Net Cash Flow.csv"))
  ETF_measures <- (merge(ETF_measures, t(net_cash_flow[as.numeric(year)-2013,2:101]), by = "row.names"))[,-1]
  colnames(ETF_measures)[ncol(ETF_measures)] <- "Net Cash Flow"
  
  return(ETF_measures)
}


# 2) Calculate scores of each ETF for different risk profiles (HRHR, MRMR, LRLR)

calculate_scores <- function(ETF_measures) {
  # Apply scoring rule
  Scores <- ETF_measures
  
  lower_better_columns <- c('Expense Ratio', 'Sortino Ratio', 'Omega', 'MaxDrawdown', 'HHI')
  
  # Check if values are smaller than 25% quantile
  Scores[lower_better_columns] <- lapply(Scores[lower_better_columns], function(x) {
    # Convert x to numeric (if it's not already) and handle missing values
    x <- as.numeric(x)
    ifelse(x < quantile(x, 0.25, na.rm = TRUE), 1, 0)
  })
  
  higher_better_columns <- setdiff(names(Scores)[-1], lower_better_columns)
  
  # Check if values are greater than 75% quantile
  Scores[higher_better_columns] <- lapply(Scores[higher_better_columns], function(x) {
    x <- as.numeric(x)
    ifelse(x > quantile(x, 0.75, na.rm = TRUE), 1, 0)
  })
  
  # Convert the NAs to score 0
  Scores[,-1] <- lapply(Scores[,-1], function(x) {
    ifelse(is.na(x), 0, x)
  })
  
  # Apply risk-weighting rule
  Scores$HRHR =  1*(Scores$`Expense Ratio` +  Scores$`Dividend Yield` + Scores$`Net Cash Flow`) + 2/3*( Scores$`Sortino Ratio`+ Scores$SharpeRatio) + 1/3*( Scores$Omega +  Scores$VaR +  Scores$`Expected Shortfall` + Scores$MaxDrawdown) + 2/3*( Scores$HHI +  Scores$HHI +  Scores$ESG)
  
  Scores$MRMR = 1/3*(Scores$`Expense Ratio` +  Scores$`Dividend Yield` + Scores$`Net Cash Flow`) + 1*( Scores$`Sortino Ratio`+ Scores$SharpeRatio) + 1/3*( Scores$Omega +  Scores$VaR +  Scores$`Expected Shortfall` + Scores$MaxDrawdown) + 2/3*( Scores$HHI +  Scores$HHI +  Scores$ESG)
  
  Scores$LRLR = 1/3*(Scores$`Expense Ratio` +  Scores$`Dividend Yield` + Scores$`Net Cash Flow`) + 2/3*( Scores$`Sortino Ratio`+ Scores$SharpeRatio) + 1*( Scores$Omega +  Scores$VaR +  Scores$`Expected Shortfall` + Scores$MaxDrawdown) + 2/3*( Scores$HHI +  Scores$HHI +  Scores$ESG)
  
  return(Scores)
}


# 3) Get each year's TOP25 ETF for HRHR, MRMR, LRLR respectively

get_top_etf <- function(year) {
  ETF_measures <- prep_etf(year)
  Scores <- calculate_scores(ETF_measures)
  
  # Select TOP 25 ETFs for each profile
  top_indices_hrhr <- order(Scores$HRHR, decreasing = TRUE)[1:25]
  top_indices_mrmr <- order(Scores$MRMR, decreasing = TRUE)[1:25]
  top_indices_lrlr <- order(Scores$LRLR, decreasing = TRUE)[1:25]
  
  top_25_etfs_hrhr <- Scores$ETF[top_indices_hrhr]
  top_25_etfs_mrmr <- Scores$ETF[top_indices_mrmr]
  top_25_etfs_lrlr <- Scores$ETF[top_indices_lrlr]
  
  # Create a data frame Scores with the top 25 ETFs from each column
  ETF_chosen <- data.frame(HRHR = top_25_etfs_hrhr, MRMR = top_25_etfs_mrmr, LRLR = top_25_etfs_lrlr)
  
  return(ETF_chosen)
}


# Get return data for annual chosen ETFs in each profile

get_top_etf_returns <- function(year) {
  ETF_chosen <- get_top_etf(year)
  
  # Accessing the cleaned asset returns for the year
  cleaned_returns <- asset_returns_cleaned_list[[year]]
  
  # Extracting the returns for chosen ETFs
  returns_hrhr <- cleaned_returns[, ETF_chosen$HRHR]
  returns_mrmr <- cleaned_returns[, ETF_chosen$MRMR]
  returns_lrlr <- cleaned_returns[, ETF_chosen$LRLR]
  
  list(HRHR = returns_hrhr, MRMR = returns_mrmr, LRLR = returns_lrlr)
}
