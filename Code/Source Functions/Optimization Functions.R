## Scoring
# 1) Prepare ETF data, combining measured data and web data

# Define a function as 'prep_etf(year)': Prepare ETF data, combining measured data and web data
prep_etf <- function(year, return_data_list = asset_returns_cleaned_list, 
                     data1 = web_data1, data2 = web_data2) {
  
  subset_data_cleaned <- return_data_list[[as.character(year)]]
  
  # Calculate the Risk Measures 
  # add more comments
  sharpe_ratio <- SharpeRatio(subset_data_cleaned, Rf = 0, FUN = "StdDev")
  mdd <- maxDrawdown(subset_data_cleaned)
  omega <- Omega(subset_data_cleaned)
  var <- VaR(subset_data_cleaned) # 0.95
  es <- ETL(subset_data_cleaned)
  sr <- JFE::SortinoRatio(subset_data_cleaned)
  
  # Calculate the ETF measure for each year
  ETF_measure <- t(rbind(sharpe_ratio, mdd, omega, var, es, sr))
  colnames(ETF_measure) <- c("SharpeRatio", "MaxDrawdown", "Omega",
                             "VaR", "Expected Shortfall", "Sortino Ratio")
  
  ETF_measures <- merge(ETF_measure, data1, by = "row.names")
  colnames(ETF_measures)[1] <- "ETF"
  
  ETF_measures <- ETF_measures[, !(names(ETF_measures) %in% c("ETF.Ticker", "Full.name","Inception", "Change.of.Annual.AUM", "Return", "WebVaR", "Expected.Shortfall", "Sharpe.Ratio", "Sortino.ratio","Omega.ratio", "Max..Drawdown", "Segment.Benchmark"))]
  row.names(ETF_measures) <- ETF_measures[,1]
  
  # Add the net cash flow to 'ETF_measures'
  ETF_measures <- (merge(ETF_measures, t(data2[as.numeric(year)-2013,2:101]), by = "row.names"))[,-1]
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


## Optimization
# a) Pull the daily returns for one specific year and specific ETFs, return a data frame

One_year_daily_return <- function(ETFs, year) {
  year = as.character(year)
  ETF_yearly_return <- asset_returns_cleaned_list[[year]][,ETFs]
  return(ETF_yearly_return) 
}

# b) Calculate the GMV weights based on return of the previous period

GMV_weights <- function(data){
  iqr_values <- apply(data, 2, IQR)
  if (any(iqr_values == 0)){
    Sigma_inv1 <- solve(cov(data), tol = 1e-43)
  } else{
    Sigma_inv1 <- solve(cov.mcd(data)$cov, tol = 1e-43) # manually set a tolerance rate
  }
  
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
  iqr_values <- apply(data, 2, IQR)
  if (any(iqr_values == 0)){
    Sigma_inv <- solve(cov(data), tol = 1e-43)
  } else{
    Sigma_inv <- solve(cov.mcd(data)$cov, tol = 1e-43) # manually set a tolerance rate
  }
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
  } else{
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
# New added functions

plot_merged_scores <- function(merged_scores, group = "HRHR") {
  
  group_columns <- grep(paste0("^", group), names(merged_scores), value = TRUE)
  
  # Create dataframe with ETF column and specified group columns
  group_score_change <- merged_scores[, c("ETF", group_columns)]
  
  # Rename columns to represent years
  colnames(group_score_change)[-1] <- paste0(2014:2022)
  
  # Reshape the data for plotting
  group_score_change_long <- reshape2::melt(group_score_change, id.vars = "ETF", variable.name = "Year", value.name = group)
  
  # Convert Year to numeric
  group_score_change_long$Year <- as.numeric(group_score_change_long$Year)
  
  # Define a color palette with distinct colors for each ETF
  colors <- rainbow(length(unique(group_score_change_long$ETF)))
  
  # Plot
  ggplot(data = group_score_change_long, aes(x = Year, y = !!rlang::sym(group), group = ETF, color = ETF)) +
    geom_line() +
    labs(x = "Year", y = paste0(group, " Score"), title = paste0("Change in ", group, " Score Over Years for Each ETF")) +
    theme_minimal() +
    scale_color_manual(values = colors, name = "ETF") +
    theme(legend.position = "right")
}

plot_merged_ETFs <- function(group = "HRHR") {
  # Extract ETF names from scores_2022
  ETF_names <- scores_2022$ETF
  
  # Create a dataframe with one column for ETF names
  empty_dataframe <- data.frame(ETF = ETF_names, stringsAsFactors = FALSE)
  
  # Add empty columns for each year from 2014 to 2022
  for (year in 2014:2022) {
    empty_dataframe[[as.character(year)]] <- 0
  }
  for (i in 2014:2022) {
    # Check if group values in top_etf_XXXX are in empty_dataframe$ETF
    group_values <- get(paste0("top_etf_", i))[[group]]
    matching_ETF <- group_values %in% empty_dataframe$ETF
    # Set corresponding cells in empty_dataframe to 1 where ETF names match
    empty_dataframe[empty_dataframe$ETF %in% group_values, as.character(i)] <- ifelse(matching_ETF, 1, 0)
  }
  
  # Convert empty_dataframe to long format
  empty_dataframe_long <- melt(empty_dataframe[1:47,], id.vars = "ETF", variable.name = "Year", value.name = "Change")
  empty_dataframe_long$Year <- as.numeric(empty_dataframe_long$Year)
  
  # Plot heatmap for the first half of ETFs
  p1 <- ggplot(data = empty_dataframe_long, aes(x = Year, y = as.character(ETF), fill = Change)) +
    geom_tile() +
    labs(x = "Year", y = "ETF", title = paste("Change in ETF Selection Over Years (First Half) - Group:", group)) +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  
  # Convert empty_dataframe to long format for the second half of ETFs
  empty_dataframe_long <- melt(empty_dataframe[48:94,], id.vars = "ETF", variable.name = "Year", value.name = "Change")
  empty_dataframe_long$Year <- as.numeric(empty_dataframe_long$Year)
  
  # Plot heatmap for the second half of ETFs
  p2 <- ggplot(data = empty_dataframe_long, aes(x = Year, y = as.character(ETF), fill = Change)) +
    geom_tile() +
    labs(x = "Year", y = "ETF", title = paste("Change in ETF Selection Over Years (Second Half) - Group:", group)) +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  
  # Return a list containing both plots
  return(list(p1, p2))
}

# Define a function to generate heatmap of ETF screening for a given year
generate_heatmap <- function(year) {
  scores <- get_top_etf_scores(year)
  
  # Melt the scores data frame for plotting
  melted_scores <- melt(scores, id.vars = "ETF", variable.name = "Profile", value.name = "Score")
  
  # Plot the heatmap
  plot <- ggplot(melted_scores, aes(x = Profile, y = ETF, fill = Score)) +
    geom_tile() +
    scale_fill_gradient(low = "blue", high = "red") +
    theme_minimal() +
    labs(title = paste("ETF Screening Heatmap", year), x = "Profile", y = "ETF", fill = "Score") +
    theme(axis.text.x = element_text(angle = 56, hjust = 1))
  print(plot)
}

# Define a function to get score of each chosen ETF each year
get_top_etf_scores <- function(year) {
  ETF_chosen <- get_top_etf(year)
  ETF_measures <- prep_etf(year)
  
  Scores <- calculate_scores(ETF_measures)
  
  # Create a data frame for different profiles with ETF and its score individually
  scores_hrhr <- Scores[match(ETF_chosen$HRHR, Scores$ETF), c("ETF", "HRHR")]
  scores_mrmr <- Scores[match(ETF_chosen$MRMR, Scores$ETF), c("ETF", "MRMR")]
  scores_lrlr <- Scores[match(ETF_chosen$LRLR, Scores$ETF), c("ETF", "LRLR")]
  
  colnames(scores_hrhr)[2] <- "HRHR"
  colnames(scores_mrmr)[2] <- "MRMR"
  colnames(scores_lrlr)[2] <- "LRLR"
  
  # Create a data frame to combine 3 data frames
  Scores <- Reduce(function(x, y) merge(x, y, by="ETF", all=TRUE), list(scores_hrhr, scores_mrmr, scores_lrlr))
  
  # Set row names to ETF names for clarity and remove the ETF column
  row.names(Scores) <- Scores$ETF
  Scores$ETF <- row.names(Scores)
  
  return(Scores)
}

plot_merged_RiskMeasures <- function(year, risk_measure = "SharpeRatio") {
  
  # Get the data frames for the specified year
  top_etf <- get(paste0("top_etf_", year))
  ETF_measures <- get(paste0("ETF_measures_", year))
  
  # Constructing the new data frame
  new_df <- data.frame(group = rep(names(top_etf), each = nrow(top_etf)),
                       ETF = unlist(top_etf),
                       stringsAsFactors = FALSE)
  
  # Merge with ETF_measures to add the risk measure column
  new_df <- merge(new_df, ETF_measures, by = "ETF", all.x = TRUE)
  
  # Set the order of levels in the group column
  new_df$group1 <- factor(new_df$group, levels = c("HRHR", "MRMR", "LRLR"))
  
  # Plot the violin plot
  p <- ggplot(new_df, aes(x = group1, y = !!rlang::sym(risk_measure))) + 
    geom_violin() +
    geom_boxplot() +
    ggtitle(paste("Violin plot of", risk_measure, "for year", year))
  
  return(p)
}