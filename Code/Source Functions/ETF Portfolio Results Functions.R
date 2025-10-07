# ETF PORTFOLIO RESULTS, INVOLVING FEES, DIVIDENDS, AND BENCHMARKS

# 1. ETF PORTFOLIO RESULTS USING FEES AND DIVIDNEDS

# 1.a Import weights for every year and adjust date format
get_yearly_weights <- function(weights_list, year) {
  weights <- weights_list[[1]] # Assuming the weights are the first element in the list
  months <- sprintf("%02d", 1:12) # Format months with leading zeros
  colnames(weights) <- paste0(year, "-", months) # Set column names
  return(weights)
}


#1.b Combine weights in one dataframe, add one more column with 0s for 2023-01
convert_and_combine_weights <- function(weights_list) {
  # Convert row names to a column called 'ETF' for each dataframe
  weights_list <- lapply(weights_list, function(df) {
    df$ETF <- rownames(df)
    return(df)
  })
  
  # Combine all dataframes
  combined_weights <- reduce(weights_list, full_join, by = "ETF")
  
  # Replace all NAs with zeros
  combined_weights[is.na(combined_weights)] <- 0
  
  # Ensure  ETF column is the first column
  combined_weights <- combined_weights %>%
    select(ETF, everything())
  
  # Add a new month and set to 0
  combined_weights$`2023-01` <- 0
  
  return(combined_weights)
}


# 1.b case where we had uniform weights
uniform_weights <- function(combined_weights) {
  # Loop through each column except the first one
  for (col in colnames(combined_weights)[-1]) {
    # Count the number of non-zero values in the column
    count_non_zero <- sum(combined_weights[[col]] != 0)
    # Calculate the uniform weight
    uniform_weight <- ifelse(count_non_zero > 0, 1 / count_non_zero, 0)
    # Apply the uniform weight to non-zero entries
    combined_weights[[col]] <- ifelse(combined_weights[[col]] != 0, uniform_weight, 0)
  }
  return(combined_weights)
}


# 1.b case where we didnt adjust weights every month. weights would be the first weight of the month throughout the year.
adjust_weights <- function(dataframe) {
  # Loop through each year from 2015 to 2022
  for(year in 2015:2022) {
    # Loop through each month
    for(month in 2:12) {
      # Construct the column names for January and the current month
      january_col <- paste0(year, "-01")
      current_month_col <- paste0(year, "-", sprintf("%02d", month))
      
      # Check if the current month column exists in the dataframe
      if(current_month_col %in% names(dataframe)) {
        # Set the value of the current month to the value of January
        dataframe[[current_month_col]] <- dataframe[[january_col]]
      }
    }
  }
  return(dataframe)
}


# 1.c find daily returns for ETFs needed for all years and reshape dataframe. 
#  use asset_returns_cleaned_list for returns_list
get_daily_returns <- function(returns_list, combined_weights) {
  # Extract the returns for each year from the list and convert to data frames
  returns_data_frames <- lapply(returns_list[2:9], as.data.frame)
  
  # Combine all years data frames into one data frame
  daily_returns <- bind_rows(returns_data_frames)
  
  # Reshape the data frame
  long <- daily_returns %>% 
    mutate(Date = rownames(.)) %>% 
    gather(key = "ETF", value = "Value", -Date)
  daily_returns <- long %>% 
    spread(key = Date, value = Value)
  
  # Filter and reorder the daily_returns dataframe based on combined weights
  daily_returns <- daily_returns %>%
    filter(ETF %in% combined_weights$ETF) %>%
    mutate(ETF = factor(ETF, levels = combined_weights$ETF)) %>%
    arrange(ETF) %>%
    select(ETF, sort(names(daily_returns)[-1]))  # Assuming the rest of the columns are dates and should be sorted
  
  # Replace NA with 0
  daily_returns[is.na(daily_returns)] <- 0
  
  # If the ETF column is not the first column, reorder the dataframe to make it first
  daily_returns <- daily_returns[, c("ETF", setdiff(names(daily_returns), "ETF"))]
  
  # Return the final daily_returns dataframe
  return(daily_returns)
}


# 1.d get monthly returns multiplier by adding a 1 to all daily returns then multiply all the daily returns for a month for each ETF
get_monthly_returns <- function(daily_returns) {
  # Add 1 to all values except the first column
  daily_returns[-1] <- lapply(daily_returns[-1], function(x) x + 1)
  
  # Reframe data and multiply daily returns
  long_format <- gather(daily_returns, key = "Date", value = "Value", -ETF)
  
  long_format <- long_format %>%
    mutate(Date = as.Date(Date, format = "%Y-%m-%d"),
           YearMonth = floor_date(Date, "month"))
  
  long_format <- na.omit(long_format)
  
  monthly_product <- long_format %>%
    group_by(ETF, YearMonth) %>%
    summarize(Product = prod(Value, na.rm = TRUE))
  
  monthly_returns <- spread(monthly_product, key = YearMonth, value = Product)
  
  colnames(monthly_returns)[-1] <- format(as.Date(colnames(monthly_returns)[-1]), "%Y-%m")
  
  monthly_returns$`2023-01` <- 0
  
  return(monthly_returns)
}


# 1.e get the annual dividend yields and rearrange dataframe
get_div_yield <- function(div_yield, combined_weights) {
  # Filter and reorder the div_yield dataframe based on combined_weights
  div_yield_processed <- div_yield %>%
    filter(ETF %in% combined_weights$ETF) %>%
    mutate(ETF = factor(ETF, levels = combined_weights$ETF)) %>%
    arrange(ETF)
  
  # Rename columns 
  col_names <- colnames(div_yield_processed)
  col_names[-1] <- gsub("X", "", col_names[-1]) # Remove 'x' from the start
  col_names[-1] <- gsub("\\.", "-", col_names[-1]) # Replace '.' with '-'
  colnames(div_yield_processed) <- col_names
  
  #remove 2014 columns
  div_yield_processed <- div_yield_processed %>%
    select(-c(2:13))
  
  # Select and sort columns 
  div_yield_processed <- div_yield_processed %>%
    select(ETF, sort(names(div_yield_processed)[-1]))
  
  return(div_yield_processed)
}


# 1.f find investments, investment returns, fees, and dividends for each ETF every month
get_investments_returns_fees_dividends <- function(combined_weights, expense_ratio, starting_capital, monthly_returns, div_yield) {
  # Initialize variables
  capital <- starting_capital
  start_date <- ymd("2015-01-01")
  end_date <- ymd("2023-01-01")
  current_date <- start_date
  
  # Create empty dataframes based on combined_weights structure
  investments <- combined_weights
  investments[-1] <- lapply(investments[-1], function(x) ifelse(!is.na(x), 0, NA))
  investment_returns <- investments
  fees <- investments
  dividends <- investments
  
  # Loop through each month
  while(current_date <= end_date) {
    month_str <- format(current_date, "%Y-%m")
    
    if(current_date == start_date) {
      # Handle first month differently
      investments[[month_str]] <- combined_weights[[month_str]] * capital
      fees[[month_str]] <- abs(investments[[month_str]]) * expense_ratio
    } else {
      last_month_str <- format(current_date %m-% months(1), "%Y-%m")
      
      # Calculate monthly returns from investment
      investment_returns[[last_month_str]] <- investments[[last_month_str]] * monthly_returns[[last_month_str]]
      
      # subtract fees and add any dividends from previous month to our monthly returns to get new capital for the next month
      capital <- sum(investment_returns[[last_month_str]]) - 
        sum(fees[[last_month_str]]) + 
        sum(dividends[[last_month_str]])
      
      # multiply our weights by our new capital to find amount to invest for the month for each ETF
      investments[[month_str]] <- combined_weights[[month_str]] * capital
      
      # Calculate fees for the month
      fees[[month_str]] <- abs(investments[[month_str]] - investment_returns[[last_month_str]]) * expense_ratio
      
      # Calculate dividends for the month
      dividends[[month_str]] <- investments[[month_str]] * div_yield[[month_str]]
    }
    
    # Move to the next month
    current_date <- current_date %m+% months(1)
  }
  
  # Reshape dividends dataframe
  selected_columns <- c(1, grep("-12$", names(dividends)))
  dividends <- dividends[, selected_columns]
  
  # Return a list of the dataframes
  return(list(investments = investments, 
              investment_returns = investment_returns, 
              fees = fees, 
              dividends = dividends))
}


# 1.f same as above except for no_monthly_adjust and uniform weights. This funnction will make sure not to give new weight every month
get_investments_returns_fees_dividends2 <- function(combined_weights, expense_ratio, starting_capital, monthly_returns, div_yield) {
  # Initialize variables
  capital <- starting_capital
  start_date <- ymd("2015-01-01")
  end_date <- ymd("2023-01-01")
  current_date <- start_date
  
  # Create empty dataframes based on combined_weights structure
  investments <- combined_weights
  investments[-1] <- lapply(investments[-1], function(x) ifelse(!is.na(x), 0, NA))
  investment_returns <- investments
  fees <- investments
  dividends <- investments
  
  # Loop through each month
  while(current_date <= end_date) {
    month_str <- format(current_date, "%Y-%m")
    
    if(current_date == start_date) {
      # Handle first month differently
      investments[[month_str]] <- combined_weights[[month_str]] * capital
      fees[[month_str]] <- abs(investments[[month_str]]) * expense_ratio
    } else {
      last_month_str <- format(current_date %m-% months(1), "%Y-%m")
      
      # Calculate monthly returns from investment
      investment_returns[[last_month_str]] <- investments[[last_month_str]] * monthly_returns[[last_month_str]]
      
      # subtract fees and add any dividends from previous month to our monthly returns to get new capital for the next month
      capital <- sum(investment_returns[[last_month_str]]) - 
        sum(fees[[last_month_str]]) + 
        sum(dividends[[last_month_str]])
      
      # multiply our weights by our new capital to find amount to invest for the month for each ETF
      if (grepl("01$", month_str)) {
        investments[[month_str]] <- combined_weights[[month_str]] * capital
      } else {
        investments[[month_str]] <- investment_returns[[last_month_str]]
      }
      
      # Calculate fees for the month
      fees[[month_str]] <- abs(investments[[month_str]] - investment_returns[[last_month_str]]) * expense_ratio
      
      # Calculate dividends for the month
      dividends[[month_str]] <- investments[[month_str]] * div_yield[[month_str]]
    }
    
    # Move to the next month
    current_date <- current_date %m+% months(1)
  }
  
  # Reshape dividends dataframe
  selected_columns <- c(1, grep("-12$", names(dividends)))
  dividends <- dividends[, selected_columns]
  
  # Return a list of the dataframes
  return(list(investments = investments, 
              investment_returns = investment_returns, 
              fees = fees, 
              dividends = dividends))
}


# 1.g find the total investments, investment returns, fees, and dividends for every month
get_portfolio_investments_returns_fees_dividends <- function(investments, investment_returns, fees, dividends) {
  # Calculate total investments
  portfolio_investments <- investments[,-1]
  portfolio_investments <- colSums(portfolio_investments, na.rm = TRUE)
  portfolio_investments <- as.data.frame(t(portfolio_investments))
  colnames(portfolio_investments) <- colnames(investments)[2:ncol(investments)]
  
  # Calculate total investment returns
  portfolio_investment_returns <- investment_returns[,-1]
  portfolio_investment_returns <- colSums(portfolio_investment_returns, na.rm = TRUE)
  portfolio_investment_returns <- as.data.frame(t(portfolio_investment_returns))
  colnames(portfolio_investment_returns) <- colnames(investment_returns)[2:ncol(investment_returns)]
  
  # Calculate total fees
  portfolio_fees <- fees[,-1]
  portfolio_fees <- colSums(portfolio_fees, na.rm = TRUE)
  portfolio_fees <- as.data.frame(t(portfolio_fees))
  colnames(portfolio_fees) <- colnames(fees)[2:ncol(fees)]
  
  # Calculate total dividends
  portfolio_dividends <- dividends[,-1]
  portfolio_dividends <- colSums(portfolio_dividends, na.rm = TRUE)
  portfolio_dividends <- as.data.frame(t(portfolio_dividends))
  colnames(portfolio_dividends) <- colnames(dividends)[2:ncol(dividends)]
  
  # Return a list containing the total investment, total fees, and total dividends
  return(list(portfolio_investments = portfolio_investments, portfolio_investment_returns = portfolio_investment_returns, portfolio_fees = portfolio_fees, portfolio_dividends = portfolio_dividends))
}


# 1.h find final capital at the end of our investment
get_final_capital <- function(portfolio_investment_returns, portfolio_dividends, portfolio_fees) {
  final_capital <- portfolio_investment_returns$`2022-12` + portfolio_dividends$`2022-12` - portfolio_fees$`2022-12` - portfolio_fees$`2023-01`
  
  return(final_capital)
}

#h. find final return at end of our investment
get_final_return <- function(final_capital, starting_capital) {
  # Calculate the final return
  final_return <- (final_capital / starting_capital) - 1
  return(final_return)
}

#h. find total capital over time, add final capital
get_portfolio_capital <- function(portfolio_investments, final_capital) {
  portfolio_capital <- portfolio_investments
  
  # Replace the last value in the '2023-01' column with the final_capital
  portfolio_capital[nrow(portfolio_capital), "2023-01"] <- final_capital
  
  return(portfolio_capital)
}


# 1.i get daily capital of each ETF everyday
get_daily_capital <- function(daily_returns, investments) {
  # Adjust the daily returns to represent the multiplier 
  daily_returns_multiplier <- daily_returns %>%
    dplyr::mutate(across(-1, ~ .x + 1))
  
  daily_capital <- daily_returns_multiplier
  
  # Iterate over each ETF and month to calculate the daily capital
  for (etf in rownames(investments)) {
    for (month in colnames(investments)[-1]) {  # Skipping the first column which is ETF names
      # Initialize the investment amount for the month
      initial_investment <- investments[etf, month]
      # Identify the daily returns for the current month from daily_returns_multiplier
      daily_returns_data <- daily_returns_multiplier[etf, grep(month, colnames(daily_returns_multiplier))]
      
      # Calculate daily investment values by cumulatively multiplying by daily returns
      cumulative_investment <- cumprod(c(1, daily_returns_data)) * initial_investment
      
      # Assign the calculated investments to the corresponding days in daily_capital
      daily_capital[etf, grep(month, colnames(daily_returns_multiplier))] <- cumulative_investment[-1]
    }
  }
  daily_capital <- daily_capital %>%
    mutate(`2015-01-01` = investments[, '2015-01']) %>%
    relocate(`2015-01-01`, .after = ETF)
  
  return(daily_capital)
}

# 1.i get daily capital of portfolio 
get_portfolio_daily_capital <- function(daily_capital, final_capital) {
  # Calculate the total daily capital by summing across columns, excluding the first column
  total_values <- colSums(daily_capital[,-1], na.rm = TRUE)
  
  # Convert the total values to a data frame and transpose it
  HRHR_portfolio_daily_capital <- as.data.frame(t(total_values))
  
  # Assign the column names from daily_capital, excluding the first column
  colnames(HRHR_portfolio_daily_capital) <- colnames(daily_capital)[-1]
  
  # Add the final capital as a new column named '2023-01-01'
  HRHR_portfolio_daily_capital$`2023-01-01` <- final_capital
  
  # Return the resulting data frame
  return(HRHR_portfolio_daily_capital)
}

# 1.i get daily returns of portfolio
get_portfolio_daily_returns <- function(portfolio_daily_capital) {
  # Calculate daily returns, skipping the first day
  portfolio_daily_returns <- sapply(2:ncol(portfolio_daily_capital), function(i) {
    portfolio_daily_capital[1, i] / portfolio_daily_capital[1, i - 1] - 1
  })
  
  # Prepend 0 for the first day's return
  portfolio_daily_returns <- c(0, portfolio_daily_returns)
  
  # Convert to a dataframe and transpose
  portfolio_daily_returns <- data.frame(t(portfolio_daily_returns))
  
  # Update column names to match total_daily_capital's column names
  colnames(portfolio_daily_returns) <- colnames(portfolio_daily_capital)
  
  return(portfolio_daily_returns)
}

# --------------------------------------------------------------------
# 2 BENCHMARKS RESULTS

# 2.a re-adjust date format
readjust_benchmark <- function(benchmark_data) {
  # Renaming the columns by removing 'X' and replacing '.' with '-'
  names(benchmark_data) <- gsub("X", "", names(benchmark_data))  
  names(benchmark_data) <- gsub("\\.", "-", names(benchmark_data))  
  
  # Extracting the years from the column names
  # Assuming that the first column is not a year and hence should always be kept
  years <- as.numeric(substr(names(benchmark_data)[-1], 1, 4))
  
  # Create a logical vector to determine which columns to keep (2015 and later)
  columns_to_keep <- c(TRUE, years >= 2015)
  
  # Subset the dataframe based on the columns to keep
  benchmark_data <- dplyr::select(benchmark_data, which(columns_to_keep))
  
  # Return the adjusted dataframe
  return(benchmark_data)
}


# 2.b get daily returns
get_benchmark_daily_returns <- function(benchmark) {
  # Helper function to calculate daily returns for one row
  calculate_row_returns <- function(row) {
    # Calculate daily returns
    returns <- c(NA, diff(row) / head(row, -1))
    # Replace the first value with NA (as it has no previous day to compare)
    returns[1] <- 0
    return(returns)
  }
  
  # Apply the function to each row of benchmark, skipping the first column 'ETF'
  returns_data <- t(apply(benchmark[,-1], 1, calculate_row_returns))
  
  # Create a new data frame with the 'ETF' column and the returns
  benchmark_daily_returns <- data.frame(ETF = benchmark$ETF, returns_data)
  
  # Assign the original column names to the new dataframe
  colnames(benchmark_daily_returns)[-1] <- colnames(benchmark)[-1]
  
  # Return the dataframe of daily returns
  return(benchmark_daily_returns)
}

# 2.b get daily return multiplier
get_benchmark_daily_returns_multiplier <- function(benchmark_daily_returns) {
  # Copy the input dataframe
  benchmark_daily_returns_multiplier <- benchmark_daily_returns
  
  # Add 1 to each entry of the numeric columns (all except the first)
  benchmark_daily_returns_multiplier[-1] <- lapply(benchmark_daily_returns[-1], function(x) { x + 1 })
  
  # Return the modified dataframe
  return(benchmark_daily_returns_multiplier)
}


# 2.c get capital over time and dividends paid
benchmark_results <- function(benchmark_daily_returns_multiplier, benchmark_div_yield, starting_capital, fee) {
  # Initialize the capital and dividends dataframes with NA values
  capital <- benchmark_daily_returns_multiplier
  capital[-1] <- lapply(capital[-1], function(x) ifelse(!is.na(x), 0, NA))
  dividends <- capital
  
  #2015-01-02 (first day)
  capital$`2015-01-02` <- starting_capital * benchmark_daily_returns_multiplier$`2015-01-02`
  dividends$`2015-01-02` <- capital$`2015-01-02` * benchmark_div_yield$`2015-01-02`
  
  # Start the loop from the second date
  dates <- colnames(benchmark_daily_returns_multiplier)[-1] # assuming the first column is 'ETF'
  for (i in 2:length(dates)) {
    prev_date <- dates[i - 1]
    current_date <- dates[i]
    
    # Calculate capital for the current day
    capital[[current_date]] <- capital[[prev_date]] * benchmark_daily_returns_multiplier[[current_date]]
    
    # Calculate dividends for the current day
    dividends[[current_date]] <- capital[[current_date]] * benchmark_div_yield[[current_date]]
    
    # Add the previous day's dividends to the current day's capital
    if (i > 2) { # There are no dividends to add for the first day
      capital[[current_date]] <- capital[[current_date]] + dividends[[prev_date]]
    }
  }
  
  # Subtract fees from investing on the specified date
  # Please note that the fee is subtracted on a specific date '2023-01-01', which may need adjustment for different data sets
  if("2023-01-01" %in% dates) {
    capital$`2023-01-01` <- capital$`2023-01-01` - (capital$`2023-01-01` * fee) - (capital$`2015-01-02` * fee)
  }
  
  # Remove columns with all zeros in dividends dataframe
  dividends <- dividends[, !apply(dividends == 0, 2, any)]
  
  # Return both dataframes as a list
  return(list(capital = capital, dividends = dividends))
}


# 2.d get final capital and return
get_final_capital_and_return <- function(benchmark_capital) {
  # Create the new dataframe with the first column from benchmark_capital
  benchmark_final_capital_and_return <- data.frame(ETF = benchmark_capital[[1]], starting_capital=benchmark_capital[[2]])
  
  # Get the last column of benchmark_capital, rename it, and add to the new dataframe
  final_column_name <- tail(names(benchmark_capital), n=1)
  benchmark_final_capital_and_return$final_capital <- benchmark_capital[[final_column_name]]
  
  benchmark_final_capital_and_return$final_return <- benchmark_final_capital_and_return$final_capital/ 
    benchmark_final_capital_and_return$starting_capital -1
  
  # Return the new dataframe
  return(benchmark_final_capital_and_return)
}




# --------------------------------------------------------------------
# 3. Visualizations


#3.a. Time series plot of daily capital of each ETF
plot_daily_capital <- function(daily_capital) {
  # Convert the dataframe from wide to long format
  daily_capital_plot <- daily_capital %>%
    pivot_longer(cols = -ETF, names_to = "Date", values_to = "Value")
  
  # Convert the Date column to a Date object
  daily_capital_plot$Date <- as.Date(daily_capital_plot$Date, format = "%Y-%m-%d")
  
  # Create the time series plot
  daily_capital_plot <- ggplot(daily_capital_plot, aes(x = Date, y = Value, color = ETF)) +
    geom_line() +
    scale_y_continuous(labels = scales::comma) + 
    labs(title = "Capital of ETFs",
         x = "Date",
         y = "Capital") +
    theme_minimal()
  
  return(daily_capital_plot)
}

# 3.a Time series plot of daily capital of large positions
plot_daily_capital_large_positions <- function(daily_capital) {
  # Filter ETFs where the maximum capital at any time is over 100,000,000
  etfs_to_include <- daily_capital %>%
    filter(if_any(starts_with("20"), ~ . > 100000000)) %>%
    pull(ETF) %>%
    unique()
  
  # Now, filter out the rows for the ETFs to include before pivoting
  filtered_daily_capital <- daily_capital %>%
    filter(ETF %in% etfs_to_include)
  
  # Convert the dataframe from wide to long format
  daily_capital_large_positions_plot <- filtered_daily_capital %>%
    pivot_longer(cols = -ETF, names_to = "Date", values_to = "Value") %>%
    mutate(Date = as.Date(Date, format = "%Y-%m-%d"))
  
  # Create the time series plot
  ddaily_capital_large_positions_plot <- ggplot(daily_capital_large_positions_plot, aes(x = Date, y = Value, color = ETF)) +
    geom_line() +
    scale_y_continuous(labels = scales::comma) + 
    labs(title = "Capital of ETFs Over $100,000,000",
         x = "Date",
         y = "Capital") +
    theme_minimal()
  
  return(ddaily_capital_large_positions_plot)
}


# 3.b Time series plot of portfolio daily capital over time
plot_portfolio_daily_capital <- function(portfolio_daily_capital) {
  # Convert the dataframe from wide to long format for plotting
  portfolio_daily_capital_plot <- portfolio_daily_capital %>%
    pivot_longer(cols = everything(), names_to = "Date", values_to = "TotalInvestment")
  
  # Convert the 'Date' column to Date objects
  portfolio_daily_capital_plot$Date <- as.Date(portfolio_daily_capital_plot$Date, format="%Y-%m-%d")
  
  # Create the time series plot with the y-axis not in scientific notation
  portfolio_daily_capital_plot <- ggplot(portfolio_daily_capital_plot, aes(x = Date, y = TotalInvestment)) +
    geom_line() +
    scale_y_continuous(labels = scales::comma) +  # This line changes the y-axis labels
    labs(title = "Capital Of Portfolio",
         x = "Date", y = "Total Capital") +
    theme_minimal()
  
  return(portfolio_daily_capital_plot)
}

# 3.b Combined Time series plot of portfolio daily capital for every year for 3 portfolios
plot_all_portfolio_daily_capital <- function(HRHR_portfolio_daily_capital, MRMR_portfolio_daily_capital, LRLR_portfolio_daily_capital,HRHR_portfolio_daily_capital_no_fees, MRMR_portfolio_daily_capital_no_fees, LRLR_portfolio_daily_capital_no_fees ) {
  
  long_HRHR <- HRHR_portfolio_daily_capital %>%
    pivot_longer(cols = starts_with("20"), names_to = "Date", values_to = "TotalInvestment") %>%
    mutate(Portfolio = "HRHR")
  
  long_MRMR <- MRMR_portfolio_daily_capital %>%
    pivot_longer(cols = starts_with("20"), names_to = "Date", values_to = "TotalInvestment") %>%
    mutate(Portfolio = "MRMR")
  
  long_LRLR <- LRLR_portfolio_daily_capital %>%
    pivot_longer(cols = starts_with("20"), names_to = "Date", values_to = "TotalInvestment") %>%
    mutate(Portfolio = "LRLR")
  
  # Combine into one dataframe
  combined_data <- bind_rows(long_HRHR, long_MRMR, long_LRLR)
  
  # Convert the 'Date' column to Date objects
  combined_data$Date <- as.Date(combined_data$Date, format="%Y-%m-%d")
  
  # Create the time series plot with the y-axis not in scientific notation
  portfolio_daily_capital_plot <- ggplot(combined_data, aes(x = Date, y = TotalInvestment, color = Portfolio)) +
    geom_line() +
    scale_y_continuous(labels = scales::comma) +  # This line changes the y-axis labels
    labs(title = "Capital Of Portfolios",
         x = "Date", y = "Total Capital") +
    theme_minimal() +
    scale_color_manual(values = c("HRHR" = "blue", "MRMR" = "red", "LRLR" = "green"))
  
  return(portfolio_daily_capital_plot)
}

# 3.b Time series plot of portfolio daily capital for every year
plot_portfolio_daily_capital_yearly <- function(portfolio_daily_capital) {
  # List to hold plots for each year
  list_of_plots <- list()
  
  # Convert the dataframe from wide to long format for plotting
  portfolio_daily_capital_plot <- portfolio_daily_capital %>%
    pivot_longer(cols = everything(), names_to = "Date", values_to = "TotalInvestment")
  
  # Convert the 'Date' column to Date objects
  portfolio_daily_capital_plot$Date <- as.Date(portfolio_daily_capital_plot$Date, format="%Y-%m-%d")
  
  # Loop through each year and create a plot
  for (year in 2015:2022) {
    # Filter for rows where the year is the specified year
    portfolio_daily_capital_year_plot <- portfolio_daily_capital_plot %>%
      filter(year(Date) == year)
    
    # Create the time series plot for the year
    plot <- ggplot(portfolio_daily_capital_year_plot, aes(x = Date, y = TotalInvestment)) +
      geom_line() +
      scale_y_continuous(labels = scales::comma) +  # This line changes the y-axis labels
      labs(title = paste("Capital Of Portfolio (", year, ")", sep=""),
           x = "Date", y = "Total Capital") +
      theme_minimal()
    
    # Add the plot to the list of plots
    list_of_plots[[as.character(year)]] <- plot
  }
  
  return(list_of_plots)
}

# 3.b Combined Time series plot of portfolio daily capital for each year for 3 portfolios
plot_all_portfolio_daily_capital_yearly <- function(HRHR_portfolio_daily_capital, MRMR_portfolio_daily_capital, LRLR_portfolio_daily_capital) {
  # List to hold plots for each year
  list_of_plots <- list()
  
  # Function to convert wide to long format and add a portfolio column
  convert_to_long <- function(data, portfolio_name) {
    long_format <- data %>%
      pivot_longer(cols = starts_with("20"), names_to = "Date", values_to = "TotalInvestment") %>%
      mutate(Date = as.Date(Date, format="%Y-%m-%d"),
             Portfolio = portfolio_name)
    return(long_format)
  }
  
  # Convert each portfolio to long format
  long_HRHR <- convert_to_long(HRHR_portfolio_daily_capital, "HRHR")
  long_MRMR <- convert_to_long(MRMR_portfolio_daily_capital, "MRMR")
  long_LRLR <- convert_to_long(LRLR_portfolio_daily_capital, "LRLR")
  
  # Combine all portfolios into one data frame
  combined_data <- bind_rows(long_HRHR, long_MRMR, long_LRLR)
  
  # Loop through each year and create a plot
  for (year in 2015:2022) {
    # Filter for rows where the year is the specified year
    yearly_data <- combined_data %>%
      filter(year(Date) == year)
    
    # Create the time series plot for the year
    plot <- ggplot(yearly_data, aes(x = Date, y = TotalInvestment, color = Portfolio)) +
      geom_line() +
      scale_y_continuous(labels = scales::comma) +
      labs(title = paste("Capital Of Portfolio (", year, ")", sep=""),
           x = "Date", y = "Total Capital") +
      theme_minimal() +
      scale_color_manual(values = c("HRHR" = "blue", "MRMR" = "red", "LRLR" = "green"))
    
    # Add the plot to the list of plots
    list_of_plots[[as.character(year)]] <- plot
  }
  
  return(list_of_plots)
}

# 3.b Combined comparison of Time series plot of  daily capital for every year for original portfolios to no monthly re-adjustment
plot_all_portfolio_daily_capital_vs_no_month_adjust <- function(HRHR_portfolio_daily_capital, MRMR_portfolio_daily_capital, LRLR_portfolio_daily_capital,HRHR_portfolio_daily_capital_no_month_adjust, MRMR_portfolio_daily_capital_no_month_adjust, LRLR_portfolio_daily_capital_no_month_adjust ) {
  
  long_HRHR <- HRHR_portfolio_daily_capital %>%
    pivot_longer(cols = starts_with("20"), names_to = "Date", values_to = "TotalInvestment") %>%
    mutate(Portfolio = "HRHR")
  
  long_MRMR <- MRMR_portfolio_daily_capital %>%
    pivot_longer(cols = starts_with("20"), names_to = "Date", values_to = "TotalInvestment") %>%
    mutate(Portfolio = "MRMR")
  
  long_LRLR <- LRLR_portfolio_daily_capital %>%
    pivot_longer(cols = starts_with("20"), names_to = "Date", values_to = "TotalInvestment") %>%
    mutate(Portfolio = "LRLR")
  
  long_HRHR_no_month_adjust <- HRHR_portfolio_daily_capital_no_month_adjust %>%
    pivot_longer(cols = starts_with("20"), names_to = "Date", values_to = "TotalInvestment") %>%
    mutate(Portfolio = "HRHR no monthly adjustment")
  
  long_MRMR_no_month_adjust <- MRMR_portfolio_daily_capital_no_month_adjust %>%
    pivot_longer(cols = starts_with("20"), names_to = "Date", values_to = "TotalInvestment") %>%
    mutate(Portfolio = "MRMR no monthly adjustment")
  
  long_LRLR_no_month_adjust <- LRLR_portfolio_daily_capital_no_month_adjust %>%
    pivot_longer(cols = starts_with("20"), names_to = "Date", values_to = "TotalInvestment") %>%
    mutate(Portfolio = "LRLR no monthly adjustment")
  
  # Combine into one dataframe
  combined_data <- bind_rows(long_HRHR, long_MRMR, long_LRLR, long_HRHR_no_month_adjust, long_MRMR_no_month_adjust, long_LRLR_no_month_adjust)
  
  # Convert the 'Date' column to Date objects
  combined_data$Date <- as.Date(combined_data$Date, format="%Y-%m-%d")
  
  # Create the time series plot with the y-axis not in scientific notation
  portfolio_daily_capital_plot <- ggplot(combined_data, aes(x = Date, y = TotalInvestment, color = Portfolio)) +
    geom_line() +
    scale_y_continuous(labels = scales::comma) +  # This line changes the y-axis labels
    labs(title = "Capital Of Portfolios",
         x = "Date", y = "Total Capital") +
    theme_minimal() +
    scale_color_manual(values = c("HRHR" = "blue", "MRMR" = "red", "LRLR" = "green", "HRHR no monthly adjustment"= "purple", "MRMR no monthly adjustment"= "orange", "LRLR no monthly adjustment"= "dark green"))
  
  return(portfolio_daily_capital_plot)
}


# 3.b Combined comparison of Time series plot of  daily capital for every year for original portfolios and no fees portfolio
plot_all_portfolio_daily_capital_vs_no_fees <- function(HRHR_portfolio_daily_capital, MRMR_portfolio_daily_capital, LRLR_portfolio_daily_capital,HRHR_portfolio_daily_capital_no_fees, MRMR_portfolio_daily_capital_no_fees, LRLR_portfolio_daily_capital_no_fees ) {
  
  long_HRHR <- HRHR_portfolio_daily_capital %>%
    pivot_longer(cols = starts_with("20"), names_to = "Date", values_to = "TotalInvestment") %>%
    mutate(Portfolio = "HRHR")
  
  long_MRMR <- MRMR_portfolio_daily_capital %>%
    pivot_longer(cols = starts_with("20"), names_to = "Date", values_to = "TotalInvestment") %>%
    mutate(Portfolio = "MRMR")
  
  long_LRLR <- LRLR_portfolio_daily_capital %>%
    pivot_longer(cols = starts_with("20"), names_to = "Date", values_to = "TotalInvestment") %>%
    mutate(Portfolio = "LRLR")
  
  long_HRHR_no_fees <- HRHR_portfolio_daily_capital_no_fees %>%
    pivot_longer(cols = starts_with("20"), names_to = "Date", values_to = "TotalInvestment") %>%
    mutate(Portfolio = "HRHR no fees")
  
  long_MRMR_no_fees <- MRMR_portfolio_daily_capital_no_fees %>%
    pivot_longer(cols = starts_with("20"), names_to = "Date", values_to = "TotalInvestment") %>%
    mutate(Portfolio = "MRMR no fees")
  
  long_LRLR_no_fees <- LRLR_portfolio_daily_capital_no_fees %>%
    pivot_longer(cols = starts_with("20"), names_to = "Date", values_to = "TotalInvestment") %>%
    mutate(Portfolio = "LRLR no fees")
  
  # Combine into one dataframe
  combined_data <- bind_rows(long_HRHR, long_MRMR, long_LRLR, long_HRHR_no_fees, long_MRMR_no_fees, long_LRLR_no_fees)
  
  # Convert the 'Date' column to Date objects
  combined_data$Date <- as.Date(combined_data$Date, format="%Y-%m-%d")
  
  # Create the time series plot with the y-axis not in scientific notation
  portfolio_daily_capital_plot <- ggplot(combined_data, aes(x = Date, y = TotalInvestment, color = Portfolio)) +
    geom_line() +
    scale_y_continuous(labels = scales::comma) +  # This line changes the y-axis labels
    labs(title = "Capital Of Portfolios",
         x = "Date", y = "Total Capital") +
    theme_minimal() +
    scale_color_manual(values = c("HRHR" = "blue", "MRMR" = "red", "LRLR" = "green", "HRHR no fees"= "purple", "MRMR no fees"= "black", "LRLR no fees"= "orange"))
  
  return(portfolio_daily_capital_plot)
}

# 3.b Time series of capital over time if no monthy adjustment and ULST benchmark 
get_time_series_no_month_adjust_and_ulst <- function(HRHR_daily_capital_no_month_adjust, MRMR_daily_capital_no_month_adjust, LRLR_daily_capital_no_month_adjust, ULST_daily_capital) {
  # Convert dataframes to xts time series
  HRHR <- xts(t(HRHR_daily_capital_no_month_adjust), order.by = as.Date(colnames(HRHR_daily_capital_no_month_adjust)))
  MRMR <- xts(t(MRMR_daily_capital_no_month_adjust), order.by = as.Date(colnames(MRMR_daily_capital_no_month_adjust)))
  LRLR <- xts(t(LRLR_daily_capital_no_month_adjust), order.by = as.Date(colnames(LRLR_daily_capital_no_month_adjust)))
  ULST <- xts(t(ULST_daily_capital), order.by = as.Date(colnames(ULST_daily_capital)))
  
  # Merge all time series by date
  merged_ts <- merge(HRHR, MRMR, LRLR, ULST, all = FALSE) # Change all=FALSE to TRUE if you want to keep all dates
  return(merged_ts)
}

# 3.b Time series plot of capital over time if no monthly adjustment and ULST benchmark 
plot_daily_capital_no_month_adjust_and_ULST <- function(time_series_data) {
  library(ggplot2)
  library(reshape2) # For melt function
  library(zoo) # For fortify.zoo
  library(scales) # For label formatting
  
  df_for_plotting <- fortify.zoo(time_series_data)
  df_long <- melt(df_for_plotting, id.vars = 'Index', variable.name = 'Portfolio', value.name = 'Capital')
  
  df_long$Portfolio <- sub("_ts", "", df_long$Portfolio)
  
  # Create the plot
  u <- ggplot(df_long, aes(x = Index, y = Capital, colour = Portfolio)) +
    geom_line() +
    scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
    scale_colour_manual(
      values = c("HRHR" = "blue", "MRMR" = "", "LRLR" = "green", "ULST" = "purple"),
      labels = c("HRHR no monthy adjustment", "LRLR no monthly adjustment", "MRMR no monthly adjustment", "ULST")  
    ) +
    labs(title = "Capital Over Time", x = "Year", y = "Capital") +
    theme_minimal() +
    theme(legend.position = "right", legend.title = element_blank()) +
    scale_y_continuous(labels = label_number()) # Adjusts y-axis labels to display as whole numbers
  
  return(u)
}




# 3.b Time series of capital over time if no fees and ULST benchmark 
get_time_series_no_fees_and_ulst <- function(HRHR_daily_capital_no_fees, MRMR_daily_capital_no_fees, LRLR_daily_capital_no_fees, ULST_daily_capital) {
  # Convert dataframes to xts time series
  HRHR <- xts(t(HRHR_daily_capital_no_fees), order.by = as.Date(colnames(HRHR_daily_capital_no_fees)))
  MRMR <- xts(t(MRMR_daily_capital_no_fees), order.by = as.Date(colnames(MRMR_daily_capital_no_fees)))
  LRLR <- xts(t(LRLR_daily_capital_no_fees), order.by = as.Date(colnames(LRLR_daily_capital_no_fees)))
  ULST <- xts(t(ULST_daily_capital), order.by = as.Date(colnames(ULST_daily_capital)))
  
  # Merge all time series by date
  merged_ts <- merge(HRHR, MRMR, LRLR, ULST, all = FALSE) # Change all=FALSE to TRUE if you want to keep all dates
  return(merged_ts)
}

# 3.b Time series plot of capital over time if no fees and ULST benchmark 
plot_daily_capital_no_fees_and_ULST <- function(time_series_data) {
  df_for_plotting <- fortify.zoo(time_series_data)
  df_long <- melt(df_for_plotting, id.vars = 'Index', variable.name = 'Portfolio', value.name = 'Capital')
  
  df_long$Portfolio <- sub("_ts", "", df_long$Portfolio)
  
  # Create the plot
  u <- ggplot(df_long, aes(x = Index, y = Capital, colour = Portfolio)) +
    geom_line() +
    scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
    scale_colour_manual(
      values = c("HRHR" = "blue", "MRMR" = "red", "LRLR" = "green", "ULST" = "purple"),
      labels = c("HRHR no fees", "MRMR no fees", "LRLR no fees", "ULST")  
    ) +
    labs(title = "Capital Over Time", x = "Year", y = "Capital") +
    theme_minimal() +
    theme(legend.position = "right", legend.title = element_blank())
  
  return(u)
}


# 3.c histogram of dividends for each year 
plot_yearly_dividends <- function(dividends) {
  # Loop through each year from 2015 to 2022
  for (year in 2015:2022) {
    # Create the column name for December of the current year in the loop
    december_column <- paste0(year, "-12")
    
    # Filter out the ETFs with zero values for the specified December
    filtered_dividends <- dividends %>%
      filter(.data[[december_column]] != 0)
    
    # Create the histogram with the filtered data
    plot <- ggplot(filtered_dividends, aes(x = ETF, y = .data[[december_column]])) + 
      geom_bar(stat = "identity") +
      theme_minimal() +
      scale_y_continuous(labels = comma) +
      labs(x = "ETF", y = "Dividend amount", title = paste("Histogram of Dividends for", year)) +
      theme(axis.text.x = element_text(angle = 90, hjust = 1))  # Rotate the x-axis labels if needed
    
    # Print the plot
    print(plot)
  }
}

# 3.c histogram of dividends by year 
plot_portfolio_dividends <- function(portfolio_dividends) {
  
  # Reshape the data from wide to long format
  df_long <- portfolio_dividends %>%
    pivot_longer(
      cols = starts_with("20"), # This selects all columns that start with '20'
      names_to = "Year",
      values_to = "Value"
    ) %>%
    filter(Value != 0) # Remove rows where the value is 0
  
  # Create the histogram with this long-format data
  plot2 <- ggplot(df_long, aes(x = Year, y = Value)) + 
    geom_bar(stat = "identity") +
    theme_minimal() +
    scale_y_continuous(labels = scales::comma) +
    labs(x = "Year", y = "Dividend amount", title = "Histogram of Dividends by Year") +
    theme(axis.text.x = element_text(angle = 90, hjust = 1))
  
  # Return the plot object
  return(plot2)
}

# 3.c histogram of dividends by year for all portfolios
plot_all_portfolio_dividends <- function(HRHR_portfolio_dividends, MRMR_portfolio_dividends, LRLR_portfolio_dividends) {
  
  # Convert from wide to long format for each portfolio
  long_HRHR <- HRHR_portfolio_dividends %>%
    pivot_longer(cols = starts_with("20"), names_to = "Year", values_to = "Dividends") %>%
    mutate(Portfolio = "HRHR") %>%
    filter(Dividends != 0) # Remove rows where the value is 0
  
  long_MRMR <- MRMR_portfolio_dividends %>%
    pivot_longer(cols = starts_with("20"), names_to = "Year", values_to = "Dividends") %>%
    mutate(Portfolio = "MRMR") %>%
    filter(Dividends != 0) # Remove rows where the value is 0
  
  long_LRLR <- LRLR_portfolio_dividends %>%
    pivot_longer(cols = starts_with("20"), names_to = "Year", values_to = "Dividends") %>%
    mutate(Portfolio = "LRLR") %>%
    filter(Dividends != 0) # Remove rows where the value is 0
  
  # Combine into one dataframe
  combined_data <- bind_rows(long_HRHR, long_MRMR, long_LRLR)
  
  # Create the histogram with this long-format data
  plot_dividends1 <- ggplot(combined_data, aes(x = Year, y = Dividends, fill = Portfolio)) + 
    geom_bar(stat = "identity", position = "dodge") +
    theme_minimal() +
    scale_y_continuous(labels = scales::comma) +
    labs(x = "Year", y = "Dividend amount", title = "Histogram of Dividends by Year") +
    theme(axis.text.x = element_text(angle = 90, hjust = 1)) +
    scale_fill_manual(values = c("HRHR" = "blue", "MRMR" = "red", "LRLR" = "green"))
  return(plot_dividends1)
}

# 3.c histogram of dividends by year for all portfolios
plot_all_portfolio_dividends_curve <- function(HRHR_portfolio_dividends, MRMR_portfolio_dividends, LRLR_portfolio_dividends) {
  
  # Convert from wide to long format for each portfolio
  long_HRHR <- HRHR_portfolio_dividends %>%
    pivot_longer(cols = starts_with("20"), names_to = "Year", values_to = "Dividends") %>%
    mutate(Portfolio = "HRHR") %>%
    filter(Dividends != 0) # Remove rows where the value is 0
  
  long_MRMR <- MRMR_portfolio_dividends %>%
    pivot_longer(cols = starts_with("20"), names_to = "Year", values_to = "Dividends") %>%
    mutate(Portfolio = "MRMR") %>%
    filter(Dividends != 0) # Remove rows where the value is 0
  
  long_LRLR <- LRLR_portfolio_dividends %>%
    pivot_longer(cols = starts_with("20"), names_to = "Year", values_to = "Dividends") %>%
    mutate(Portfolio = "LRLR") %>%
    filter(Dividends != 0) # Remove rows where the value is 0
  
  # Combine into one dataframe
  combined_data <- bind_rows(long_HRHR, long_MRMR, long_LRLR)
  
  # Convert Year to Date format
  combined_data$Year <- as.Date(paste0(combined_data$Year, "-01-01"))
  
  # Create the time series plot with this long-format data
  plot_dividends2 <- ggplot(combined_data, aes(x = Year, y = Dividends, color = Portfolio, group = Portfolio)) + 
    geom_line() +
    theme_minimal() +
    scale_y_continuous(labels = scales::comma) +
    labs(x = "Year", y = "Dividend Amount", title = "Time Series of Dividends by Year") +
    scale_color_manual(values = c("HRHR" = "blue", "MRMR" = "red", "LRLR" = "green"))
  
  return(plot_dividends2)
}


# 3.d Time series plot of portfolio fees
plot_portfolio_fees <- function(portfolio_fees) {
  # Convert from wide to long format
  long_data <- portfolio_fees %>%
    pivot_longer(cols = everything(), names_to = "Date", values_to = "Fees") %>%
    mutate(Date = ymd(paste0(Date, "-01"))) # Adding "-01" to create a date format
  
  # Plot
  portfolio_fees_plot <- ggplot(long_data, aes(x = Date, y = Fees)) +
    geom_line() +
    scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
    scale_y_continuous(labels = scales::comma) +
    labs(title = "Time Series of Portfolio Fees",
         x = "Date", y = "Fees") +
    theme_minimal()
  
  return(portfolio_fees_plot)
}

#3.d Time series plot of all portfolio fees
plot_all_portfolio_fees <- function(HRHR_portfolio_fees, MRMR_portfolio_fees, LRLR_portfolio_fees) {
  # Convert from wide to long format for each portfolio
  long_HRHR <- HRHR_portfolio_fees %>%
    pivot_longer(cols = everything(), names_to = "Date", values_to = "Fees") %>%
    mutate(Date = ymd(paste0(Date, "-01")), Portfolio = "HRHR") # Adding "-01" to create a date format
  
  long_MRMR <- MRMR_portfolio_fees %>%
    pivot_longer(cols = everything(), names_to = "Date", values_to = "Fees") %>%
    mutate(Date = ymd(paste0(Date, "-01")), Portfolio = "MRMR")
  
  long_LRLR <- LRLR_portfolio_fees %>%
    pivot_longer(cols = everything(), names_to = "Date", values_to = "Fees") %>%
    mutate(Date = ymd(paste0(Date, "-01")), Portfolio = "LRLR")
  
  # Combine into one dataframe
  combined_data <- bind_rows(long_HRHR, long_MRMR, long_LRLR)
  
  # Plot
  portfolio_fees_plot <- ggplot(combined_data, aes(x = Date, y = Fees, color = Portfolio)) +
    geom_line() +
    scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
    scale_y_continuous(labels = scales::comma) +
    labs(title = "Time Series of Portfolio Fees",
         x = "Date", y = "Fees") +
    theme_minimal() +
    scale_color_manual(values = c("HRHR" = "blue", "MRMR" = "red", "LRLR" = "green"))
  
  return(portfolio_fees_plot)
}

# 3.d Time series plot of monthly fees for each year
plot_yearly_fees <- function(result_fees) {
  
  # Assuming result_fees is your dataframe with ETFs and monthly fees
  df_long <- result_fees %>%
    pivot_longer(cols = -ETF, names_to = "Date", values_to = "Value")
  
  # Convert the Date column to a Date object
  # If the dates are like "2015-01", we assume it to mean the first day of the month for plotting
  df_long$Date <- as.Date(paste0(df_long$Date, "-01"), format = "%Y-%m-%d")
  
  # Create the time series plot with y-axis not in scientific notation
  fees_plot <- ggplot(df_long, aes(x = Date, y = Value, group = ETF, color = ETF)) +
    geom_line() +
    scale_y_continuous(labels = scales::comma) +
    labs(title = "ETF Fees Over Time",
         x = "Date",
         y = "Fees") +
    theme_minimal()
  
  # Print the plot
  return(fees_plot)
}


# 3.e Time series plot of benchmark capital
plot_benchmark_capital <- function(benchmark_capital) {
  
  # Convert the dataframe from wide to long format
  benchmark_long <- gather(benchmark_capital, Date, Capital, -ETF)
  
  # Convert the Date from character to Date type
  benchmark_long$Date <- as.Date(benchmark_long$Date, format = "%Y-%m-%d")
  
  # Get unique list of ETFs
  etfs <- unique(benchmark_long$ETF)
  
  # Create a list to store the plots
  plots <- list()
  
  # Loop through each ETF and create a plot
  for(etf in etfs) {
    # Subset the data for the ETF
    etf_data <- benchmark_long[benchmark_long$ETF == etf, ]
    
    # Create the plot
    p <- ggplot(etf_data, aes(x = Date, y = Capital)) +
      geom_line() +
      theme_minimal() +
      labs(title = paste("Time Series Plot of Capital for ETF:", etf),
           x = "Date",
           y = "Capital")
    
    # Store the plot in the list
    plots[[etf]] <- p
  }
  
  # Print the plots (optionally, you could save them to files)
  for (etf in etfs) {
    print(plots[[etf]])
  }
}

# 3.e Time series plot of all benchmark capital
plot_all_benchmark_capital <- function(benchmark_capital) {
  # Load the required libraries
  library(ggplot2)
  library(tidyr)
  library(scales) # Ensure the scales library is loaded for label formatting
  
  # Convert the dataframe from wide to long format
  benchmark_long <- gather(benchmark_capital, key = "Date", value = "Capital", -ETF)
  
  # Convert the Date from character to Date type
  benchmark_long$Date <- as.Date(benchmark_long$Date, format = "%Y-%m-%d")
  
  # Create a single plot with a line for each ETF
  all_benchmark_capital_plot <- ggplot(benchmark_long, aes(x = Date, y = Capital, group = ETF, color = ETF)) +
    geom_line() +
    theme_minimal() +
    labs(title = "Capital of Benchmarks ",
         x = "Date",
         y = "Capital") +
    scale_y_continuous(labels = label_number()) # This line formats y-axis labels as whole numbers
  
  # Print the plot
  return(all_benchmark_capital_plot)
}



# 3.f Bar Plot of dividends paid for benchmarks
plot_benchmark_dividends <- function(benchmark_dividends) {
  # Load the required libraries
  library(ggplot2)
  library(tidyr)
  library(RColorBrewer)
  library(scales) # Ensure the scales library is loaded for label formatting
  
  # Convert the dataframe from wide to long format
  benchmark_dividends_long <- gather(benchmark_dividends, key = "Date", value = "Dividend", -ETF)
  
  # Convert the Date from character to Date type
  benchmark_dividends_long$Date <- as.Date(benchmark_dividends_long$Date, format = "%Y-%m-%d")
  
  # Plot the bar plot
  ggplot(benchmark_dividends_long, aes(x = Date, y = Dividend, fill = ETF)) +
    geom_bar(stat = "identity", position = "dodge") +
    theme_minimal() +
    labs(title = "Dividend payouts",
         x = "Date",
         y = "Dividend Amount") +
    scale_fill_brewer(palette = "Set1") + # Use a color palette for distinction
    scale_y_continuous(labels = label_number()) # Formats y-axis labels as whole numbers
}

# 3.f Bar Plot of dividends paid for ULST and no month adjustment portfolios
plot_ULST_and_no_month_adjust_dividends <- function(ULST_dividends, HRHR_no_month_adj_dividends, MRMR_no_month_adj_dividends, LRLR_no_month_adj_dividends) {
  library(ggplot2)
  library(tidyr)
  library(scales) # For formatting labels as whole numbers
  
  # Combine the dataframes
  ULST_dividends$ETF <- 'ULST'
  HRHR_no_month_adj_dividends$ETF <- 'HRHR no monthy adjustment'
  MRMR_no_month_adj_dividends$ETF <- 'MRMR no monthly adjustment'
  LRLR_no_month_adj_dividends$ETF <- 'LRLR no monthly adjustment'
  
  all_dividends <- rbind(ULST_dividends, HRHR_no_month_adj_dividends, MRMR_no_month_adj_dividends, LRLR_no_month_adj_dividends)
  
  # Convert from wide to long format
  all_dividends_long <- gather(all_dividends, key = "Year", value = "Dividend", -ETF)
  
  # Convert the Year from character to Date type (assuming Year is in character format)
  all_dividends_long$Year <- as.Date(paste0(all_dividends_long$Year, "-01-01"))
  
  # Plot the bar plot
  ggplot(all_dividends_long, aes(x = Year, y = Dividend, fill = ETF)) +
    geom_bar(stat = "identity", position = "dodge") +
    theme_minimal() +
    scale_fill_manual(values = c("ULST" = "purple", "HRHR no monthy adjustment" = "blue", "MRMR no monthly adjustment" = "red", "LRLR no monthly adjustment" = "green")) +
    labs(title = "Dividend Payouts",
         x = "Year",
         y = "Dividend Amount") +
    scale_y_continuous(labels = label_number()) # Formats y-axis labels as whole numbers
}














