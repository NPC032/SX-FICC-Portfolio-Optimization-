# Bond Ladder Functions

## 1. Calculate Homogeneous Bond Ladder Portfolio Value (evaluated daily)
# Function to calculate (zero-coupon) bond price
calculate_bond_price <- function(ytm, maturity_years, face_value) {
  face_value * exp(-ytm * maturity_years)
}


# Function to create a list of investment dates and maturity dates
create_investment_maturity_dates <- function(start_date, maturity_years, investment_schedule_months, num_rungs) {
  start_date <- as.Date(start_date, format = "%Y-%m-%d")
  investment_dates <- seq.Date(from = start_date, 
                               by = paste(investment_schedule_months, "months"), 
                               length.out = num_rungs)
  maturity_dates <- investment_dates %m+% months(maturity_years * 12)
  
  return(list(investment_dates = investment_dates, maturity_dates = maturity_dates))
}


# Function to format the maturity column name
get_maturity_column <- function(maturity) {
  if (maturity < 1) {
    return(sprintf("US0%dMY", maturity*12)) # for maturities in months
  } else if (maturity >= 1 & maturity < 10) {
    return(sprintf("US0%dY", maturity)) # for maturities less than 10 years
  } else {
    return(sprintf("US%dY", maturity)) # for maturities >= 10 years
  }
}


# Function to calculate compounded interest rates based on fluctuating daily rates
calculate_compounded_rates <- function(start_date, end_date, rates_df) {
  compounded_rate <- 1
  start_date <- as.Date(start_date, format = "%Y-%m-%d")
  end_date <- as.Date(end_date, format = "%Y-%m-%d")
  if (start_date > end_date) {
    compounded_rate <- 1
  } else {
    rate <- rates_df[rates_df$Date >= start_date & rates_df$Date <= end_date, 2]
    daily_rate <- (1 + rate/100)^(1/365) - 1
    compounded_rate <- prod(1 + daily_rate)
  }
  
  return(compounded_rate)
}


# Function to calculate bond values 
calculate_bond_values <- function(t, maturity, investment_schedule, num_rungs) {
  t <- as.Date(t, format = "%Y-%m-%d")
  
  # Constants
  initial_capital <- 500e6
  face_value <- 1000
  start_date <- "2015-01-01"
  end_date <- "2022-12-31"
  
  start_date <- as.Date(start_date, format = "%Y-%m-%d")
  end_date <- as.Date(end_date, format = "%Y-%m-%d")
  max_num_rungs <- 96
  
  num_rungs <- min(num_rungs, max_num_rungs)
  investment_per_rung <- initial_capital / num_rungs
  investment_dates_maturity <- create_investment_maturity_dates(start_date, maturity, investment_schedule, num_rungs)
  investment_dates <- investment_dates_maturity$investment_dates
  maturity_dates <- investment_dates_maturity$maturity_dates
  maturity_column <- get_maturity_column(maturity)

  total_bond_values <- 0
  extended_investment_dates <- c(investment_dates, end_date+1)
  m <- which(t < extended_investment_dates)[1] - 1

  reduced_maturity <- as.integer(maturity_dates[1:m] - t)

  ytm_values <- sapply(investment_dates[1:m], function(date) {
    ytm <- Bond_data_NS_filtered[Bond_data_NS_filtered$Date == as.Date(date), maturity_column]
    if(length(ytm) > 0) {
      return(ytm / 100)
    } else {
      return(NA)
    }
  })

  yt_values <- sapply(reduced_maturity, function(days) {
    if (days >= 0 && as.character(days) %in% colnames(Yield_data_NS_filtered)) {
      yt <- Yield_data_NS_filtered[Yield_data_NS_filtered$Date == as.Date(t), as.character(days)]
      yt <- (1 + yt/100)^(1/365) - 1
      return(ifelse(length(yt) > 0, yt, NA))
    } # else (days < 0) or the column does not exist
    return(NA)
  })

  for (i in seq_len(m)) {
    if (!is.na(ytm_values[i])) {
      bond_price <- calculate_bond_price(ytm_values[i], maturity, face_value)
      if (bond_price > 0) {
        num_bonds <- floor(investment_per_rung / bond_price)
        if (num_bonds > 0) {
          if (reduced_maturity[i] > 0) {
            bond_value <- investment_per_rung * exp(-reduced_maturity[i] * yt_values[i])
          } else if (reduced_maturity[i] == 0) {
            if (t == extended_investment_dates[i + 1]) {
              bond_value <- investment_per_rung
            } else {
              bond_value <- 0
            }
          } else { # reduced_maturity[i] < 0
            bond_value <- 0
          }
          total_bond_values <- total_bond_values + bond_value
        }
      }
    }
  }

  return(total_bond_values)
}


# Function to calculate cash account value
calculate_cash_account_value <- function(t, maturity, investment_schedule, num_rungs) {
  t <- as.Date(t, format = "%Y-%m-%d")
  
  # Constants
  initial_capital <- 500e6
  face_value <- 1000
  start_date <- "2015-01-01"
  end_date <- "2022-12-31"
  
  # Initial Setup
  start_date <- as.Date(start_date, format = "%Y-%m-%d")
  end_date <- as.Date(end_date, format = "%Y-%m-%d")
  max_num_rungs <- 96
  
  num_rungs <- min(num_rungs, max_num_rungs)
  investment_per_rung <- initial_capital / num_rungs
  investment_dates_maturity <- create_investment_maturity_dates(start_date, maturity, investment_schedule, num_rungs)
  investment_dates <- investment_dates_maturity$investment_dates
  maturity_dates <- investment_dates_maturity$maturity_dates
  maturity_column <- get_maturity_column(maturity)
  
  X <- initial_capital # initial cash value at the beginning
  
  extended_maturity_dates <- c(maturity_dates, end_date+1)
  n <- which(extended_maturity_dates <= t)
  n <- ifelse(length(n) > 0, tail(n, 1) + 1, 1)
  
  for (k in 1:n) {
    ytm <- Bond_data_NS_filtered[Bond_data_NS_filtered$Date == as.Date(investment_dates[k-1]), maturity_column] / 100
    bond_price <- calculate_bond_price(ytm, maturity, face_value)
    num_bonds <- floor(investment_per_rung / bond_price)
    
    if (k == 1) {
      extended_investment_dates <- c(investment_dates, end_date+1)
      m <- which(maturity_dates[k] >= extended_investment_dates[-length(extended_investment_dates)] & maturity_dates[k] < extended_investment_dates[-1])[1]
      m <- ifelse(is.na(m), num_rungs, m)
      
      if (t < maturity_dates[k] & t > 0) {
        for (j in 1:m) {
          if (j == 1) {
            if (t >= extended_investment_dates[j] & t < extended_investment_dates[j+1]) {
              compounded_rates <- calculate_compounded_rates(extended_investment_dates[j], t-1, EFFR_data_filtered)
              total_cash_values <- compounded_rates * (X - investment_per_rung)
              break
            } else { # (t < extended_investment_dates[j] || t >= extended_investment_date[j+1])
              compounded_rates <- calculate_compounded_rates(extended_investment_dates[j], extended_investment_dates[j+1]-1, EFFR_data_filtered)
              total_cash_values <- compounded_rates * (X - investment_per_rung)
            }
          } else { # (j > 1)
            if (t >= extended_investment_dates[j] & t < extended_investment_dates[j+1]) {
              compounded_rates <- calculate_compounded_rates(extended_investment_dates[j], t-1, EFFR_data_filtered)
              total_cash_values <- compounded_rates * (total_cash_values - investment_per_rung)
              break
            } else { # (t < extended_investment_dates[j] || t >= extended_investment_date[j+1])
              compounded_rates <- calculate_compounded_rates(extended_investment_dates[j], extended_investment_dates[j+1]-1, EFFR_data_filtered)
              total_cash_values <- compounded_rates * (total_cash_values - investment_per_rung)
            }
          }
        } # end loop
        
      } else { # (t >= maturity_dates[k])
        if (extended_investment_dates[m+1] != maturity_dates[k]) {
          for (j in (1:m-1)) {
            if (m == 1) {
              start <- extended_investment_dates[m]
              end <- maturity_dates[k] - 1
              compounded_rates <- calculate_compounded_rates(start, end, EFFR_data_filtered)
              total_cash_values <- compounded_rates * (X - investment_per_rung)
            } else { # (m > 1)
              if (j == 1) {
                compounded_rates <- calculate_compounded_rates(extended_investment_dates[j], extended_investment_dates[j+1]-1, EFFR_data_filtered)
                total_cash_values <- compounded_rates * (X - investment_per_rung)
              } else if (j > 1 & j < m-1) {
                compounded_rates <- calculate_compounded_rates(extended_investment_dates[j], extended_investment_dates[j+1]-1, EFFR_data_filtered)
                total_cash_values <- compounded_rates * (total_cash_values - investment_per_rung)
              } else if (j == m-1) {
                start <- extended_investment_dates[j]
                end <- maturity_dates[k] - 1
                compounded_rates <- calculate_compounded_rates(start, end, EFFR_data_filtered)
                total_cash_values <- compounded_rates * (total_cash_values - investment_per_rung)
              }
            }
          } # end loop
        } else { # (extended_investment_dates[m+1] == maturity_dates[k])
          for (j in (1:m)) {
            if (m == 1) {
              start <- extended_investment_dates[m]
              end <- maturity_dates[k] - 1
              compounded_rates <- calculate_compounded_rates(start, end, EFFR_data_filtered)
              total_cash_values <- compounded_rates * (X - investment_per_rung)
            } else { # (m > 1)
              if (j == 1) {
                compounded_rates <- calculate_compounded_rates(extended_investment_dates[j], extended_investment_dates[j+1]-1, EFFR_data_filtered)
                total_cash_values <- compounded_rates * (X - investment_per_rung)
              } else if (j > 1 & j < m) {
                compounded_rates <- calculate_compounded_rates(extended_investment_dates[j], extended_investment_dates[j+1]-1, EFFR_data_filtered)
                total_cash_values <- compounded_rates * (total_cash_values - investment_per_rung)
              } else if (j == m) {
                start <- extended_investment_dates[j]
                end <- maturity_dates[k] - 1
                compounded_rates <- calculate_compounded_rates(start, end, EFFR_data_filtered)
                total_cash_values <- compounded_rates * (total_cash_values - investment_per_rung)
              }
            }
          } # end loop
        }
        
      }
      
    } else { # (k >= 2)
      later_than_end <- maturity_dates > end_date
      dates_before_end <- maturity_dates[!later_than_end]
      dates_after_end <- maturity_dates[later_than_end]
      ordered_extended_maturity_dates <- c(dates_before_end, end_date+1, dates_after_end)
      s <- max(which(extended_investment_dates <= ordered_extended_maturity_dates[k-1]))
      m <- ifelse(any(extended_investment_dates <= ordered_extended_maturity_dates[k]), max(which(extended_investment_dates <= ordered_extended_maturity_dates[k])), s)
      
      if (t >= ordered_extended_maturity_dates[k-1] & t < ordered_extended_maturity_dates[k]) {
        for (j in s:m) {
          if (j == s) {
            if (t >= extended_investment_dates[j] & t < extended_investment_dates[j+1]) {
              compounded_rates <- calculate_compounded_rates(ordered_extended_maturity_dates[k-1], t-1, EFFR_data_filtered)
              total_cash_values <- compounded_rates * (total_cash_values + face_value * num_bonds)
              break
            } else { # (t < extended_investment_dates[j] || t >= extended_investment_date[j+1])
              compounded_rates <- calculate_compounded_rates(ordered_extended_maturity_dates[k-1], extended_investment_dates[j+1]-1, EFFR_data_filtered)
              total_cash_values <- compounded_rates * (total_cash_values + face_value * num_bonds)
            }
          } else { # (j > s)
            if (t >= extended_investment_dates[j] & t < extended_investment_dates[j+1]) {
              compounded_rates <- calculate_compounded_rates(extended_investment_dates[j], t-1, EFFR_data_filtered)
              total_cash_values <- compounded_rates * (total_cash_values - investment_per_rung + face_value * num_bonds)
              break
            } else { # (t < extended_investment_dates[j] || t >= extended_investment_date[j+1])
              compounded_rates <- calculate_compounded_rates(extended_investment_dates[j], extended_investment_dates[j+1]-1, EFFR_data_filtered)
              total_cash_values <- compounded_rates * (total_cash_values - investment_per_rung + face_value * num_bonds)
            }
          }
        } # end loop
        
      } else { # (t >= ordered_extended_maturity_dates[k])
        if (extended_investment_dates[m+1] != ordered_extended_maturity_dates[k]) {
          for (j in (s:(m-1))) {
            if (m == s) {
              start <- investment_dates[m]
              end <- ordered_extended_maturity_dates[k] - 1
              compounded_rates <- calculate_compounded_rates(start, end, EFFR_data_filtered)
              total_cash_values <- compounded_rates * (total_cash_values - investment_per_rung + face_value * num_bonds)
            } else { # (m > s)
              if (j >= s & j < m-1) {
                compounded_rates <- calculate_compounded_rates(extended_investment_dates[j], extended_investment_dates[j+1]-1, EFFR_data_filtered)
                total_cash_values <- compounded_rates * (total_cash_values - investment_per_rung + face_value * num_bonds)
              } else if (j == m-1) {
                start <- extended_investment_dates[j]
                end <- ordered_extended_maturity_dates[k] - 1
                compounded_rates <- calculate_compounded_rates(start, end, EFFR_data_filtered)
                total_cash_values <- compounded_rates * (total_cash_values - investment_per_rung + face_value * num_bonds)
              }
            }
          } # end loop
        } else { # (extended_investment_dates[m+1] == ordered_extended_maturity_dates[k])
          for (j in (s:m)) {
            if (m == s) {
              start <- investment_dates[m]
              end <- ordered_extended_maturity_dates[k] - 1
              compounded_rates <- calculate_compounded_rates(start, end, EFFR_data_filtered)
              total_cash_values <- compounded_rates * (total_cash_values - investment_per_rung + face_value * num_bonds)
            } else { # (m > s)
              if (j >= s & j < m) {
                compounded_rates <- calculate_compounded_rates(extended_investment_dates[j], extended_investment_dates[j+1]-1, EFFR_data_filtered)
                total_cash_values <- compounded_rates * (total_cash_values - investment_per_rung + face_value * num_bonds)
              } else if (j == m) {
                start <- extended_investment_dates[j]
                end <- ordered_extended_maturity_dates[k] - 1
                compounded_rates <- calculate_compounded_rates(start, end, EFFR_data_filtered)
                total_cash_values <- compounded_rates * (total_cash_values - investment_per_rung + face_value * num_bonds)
              }
            }
          } # end loop
        }
        
      }
    }
    
  }
  
  return(total_cash_values)
}


# Function to calculate homogeneous bond ladders portfolio values
calculate_bl_portfolio_value <- function(t, maturity, investment_schedule, num_rungs) {
  # Calculate Bond Values
  bond_values <- calculate_bond_values(t, maturity, investment_schedule, num_rungs)
  
  # Calculate Cash Account Value
  cash_account <- calculate_cash_account_value(t, maturity, investment_schedule, num_rungs)
  
  # Bond Ladder Portfolio Value Calculation
  bl_portfolio_value <- bond_values + cash_account
  
  return(bl_portfolio_value)
}


## 2. Calculate log return based on different time period or situations (since now we have portfolio value)
# Function to calculate daily bond ladder portfolio log return
calculate_bl_log_return_daily <- function(t, maturity, investment_schedule, num_rungs) {
  t <- as.Date(t, format = "%Y-%m-%d")
  start_date <- "2015-01-01"
  start_date <- as.Date(start_date, format = "%Y-%m-%d")
  
  bl_value <- calculate_bl_portfolio_value(t, maturity, investment_schedule, num_rungs)
  
  if (t <= start_date) {
    bl_value0 <- bl_value
  } else {
    bl_value0 <- calculate_bl_portfolio_value(t-1, maturity, investment_schedule, num_rungs)
  }
  
  bl_log_return_daily <- log(bl_value / bl_value0)
  
  return(bl_log_return_daily)
}


# Function to calculate the cumulative bond ladder portfolio daily log return for months in one year
calculate_bl_log_returns_cum_monthly_year <- function(year, maturity, investment_schedule, num_rungs) {
  bl_log_returns_cum_monthly_year <- numeric(12)
  
  for (month in 1:12) {
    start_of_month <- as.Date(glue::glue("{year}-{sprintf('%02d', month)}-01"))
    end_of_month <- ceiling_date(start_of_month, "month") - days(1)
    
    bl_log_return_cum_monthly <- 0
    date_seq <- seq.Date(start_of_month, end_of_month, by = "day")
    
    for (date in date_seq) {
      bl_log_return_daily <- calculate_bl_log_return_daily(date, maturity, investment_schedule, num_rungs)
      bl_log_return_cum_monthly <- bl_log_return_cum_monthly + bl_log_return_daily
    }
    
    bl_log_returns_cum_monthly_year[month] <- bl_log_return_cum_monthly
  }
  
  return(bl_log_returns_cum_monthly_year)
}


# Function to calculate cumulative bond ladder portfolio daily log return for year
calculate_bl_log_return_cum <- function(year, maturity, investment_schedule, num_rungs) {
  start_date <- as.Date(paste0(year, "-01-01"))
  end_date <- as.Date(paste0(year, "-12-31"))
  date_seq <- seq.Date(start_date, end_date, by = "day")
  bl_log_return_cum <- 0
  
  for (date in date_seq) {
    bl_log_return_daily <- calculate_bl_log_return_daily(date, maturity, investment_schedule, num_rungs)
    bl_log_return_cum <- bl_log_return_cum + bl_log_return_daily
  }
  
  bl_log_return_cum <- bl_log_return_cum
  return(bl_log_return_cum)
}


# Get a data frame containing 3 variables, annual cum log return, and monthly cum log returns for one year
get_log_returns_df <- function(year) {
  maturity_mapping <- c("US01MY" = 1/12, "US02MY" = 2/12, "US03MY" = 3/12, "US04MY" = 4/12, 
                        "US06MY" = 6/12, "US01Y" = 1, "US02Y" = 2, "US03Y" = 3, "US05Y" = 5, 
                        "US07Y" = 7, "US10Y" = 10, "US20Y" = 20, "US30Y" = 30)
  investment_schedule_mapping <- c("Monthly" = 1, "Quarterly" = 3, "Semi-Annually" = 6, "Annually" = 12)
  max_num_rungs <- max(12 / investment_schedule_mapping * 8) # Maximum number of rungs across all schedules
  
  bl_cum_log_returns_df <- data.frame(Number_of_Rungs = integer(), 
                                     Maturity = character(), 
                                     Investment_Schedule = character(), 
                                     Cumulative_Log_Return_for_Year = numeric(),
                                     Cumulative_Log_Return_for_Month_1 = numeric(),
                                     Cumulative_Log_Return_for_Month_2 = numeric(),
                                     Cumulative_Log_Return_for_Month_3 = numeric(),
                                     Cumulative_Log_Return_for_Month_4 = numeric(),
                                     Cumulative_Log_Return_for_Month_5 = numeric(),
                                     Cumulative_Log_Return_for_Month_6 = numeric(),
                                     Cumulative_Log_Return_for_Month_7 = numeric(),
                                     Cumulative_Log_Return_for_Month_8 = numeric(),
                                     Cumulative_Log_Return_for_Month_9 = numeric(),
                                     Cumulative_Log_Return_for_Month_10 = numeric(),
                                     Cumulative_Log_Return_for_Month_11 = numeric(),
                                     Cumulative_Log_Return_for_Month_12 = numeric())
  
  for (num_rungs in 2:max_num_rungs) {
    for (schedule_name in names(investment_schedule_mapping)) {
      for (maturity_name in names(maturity_mapping)) {
        
        maturity_value <- maturity_mapping[maturity_name]
        schedule_value <- investment_schedule_mapping[schedule_name]
        
        monthly_cum_log_returns <- calculate_bl_log_returns_cum_monthly_year(year, maturity_value, schedule_value, num_rungs)
        annual_cum_log_return <- calculate_bl_log_return_cum(year, maturity_value, schedule_value, num_rungs)
        
        new_row <- data.frame(Number_of_Rungs = num_rungs, 
                              Maturity = maturity_name, 
                              Investment_Schedule = schedule_name, 
                              Cumulative_Log_Return_for_Year = annual_cum_log_return,
                              Cumulative_Log_Return_for_Month_1 = monthly_cum_log_returns[1],
                              Cumulative_Log_Return_for_Month_2 = monthly_cum_log_returns[2],
                              Cumulative_Log_Return_for_Month_3 = monthly_cum_log_returns[3],
                              Cumulative_Log_Return_for_Month_4 = monthly_cum_log_returns[4],
                              Cumulative_Log_Return_for_Month_5 = monthly_cum_log_returns[5],
                              Cumulative_Log_Return_for_Month_6 = monthly_cum_log_returns[6],
                              Cumulative_Log_Return_for_Month_7 = monthly_cum_log_returns[7],
                              Cumulative_Log_Return_for_Month_8 = monthly_cum_log_returns[8],
                              Cumulative_Log_Return_for_Month_9 = monthly_cum_log_returns[9],
                              Cumulative_Log_Return_for_Month_10 = monthly_cum_log_returns[10],
                              Cumulative_Log_Return_for_Month_11 = monthly_cum_log_returns[11],
                              Cumulative_Log_Return_for_Month_12 = monthly_cum_log_returns[12])
        
        bl_cum_log_returns_df <- rbind(bl_cum_log_returns_df, new_row)
      }
    }
  }
  
  return(bl_cum_log_returns_df)
}

## 3. Determine best homo BL configurations for HRHR, MRMR, LRLR

## 3.1 Yearly Assessment
# Get scores of all possible configurations under different risk profiles for a given year
get_config_scores_annually <- function(year, max_drawdown_threshold = 0.20) {
  annual_inflation_rate <- 0.02 # Assume an annual inflation rate of 2%
  monthly_inflation_rate <- (1 + annual_inflation_rate)^(1/12) - 1
  
  filename <- paste0("bl_cum_log_returns_df_", year, ".csv")
  data <- read.csv(filename)
  
  # Convert log returns to monthly returns and calculate excess returns
  data <- data %>%
    mutate(across(contains("Cumulative_Log_Return"), ~exp(.x) - 1 - monthly_inflation_rate, .names = "Monthly_Excess_{.col}")) %>%
    rowwise() %>%
    mutate(
      Average_Excess_Return = mean(c_across(contains("Monthly_Excess")), na.rm = TRUE),
      Std_Dev = sd(c_across(contains("Monthly_Excess")), na.rm = TRUE),
      Cumulative_Return = prod(1 + c_across(contains("Monthly_Excess"))),
      Drawdown = max(1 - Cumulative_Return / cummax(Cumulative_Return), na.rm = TRUE),
      VaR = quantile(c_across(contains("Monthly_Excess")), 0.05, na.rm = TRUE)
    ) %>%
    ungroup() %>%
    filter(Drawdown <= max_drawdown_threshold)
  
  normalize <- function(x) {
    (x - min(x, na.rm = TRUE)) / (max(x, na.rm = TRUE) - min(x, na.rm = TRUE))
  }
  
  # Normalize the scores
  data <- data %>%
    mutate(
      Normalized_Average_Excess_Return = normalize(Average_Excess_Return),
      Normalized_VaR = normalize(VaR)
    )
  
  weights <- list(
    HRHR = c(Average_Excess_Return = 3, VaR = -2.5),
    MRMR = c(Average_Excess_Return = 1.8, VaR = -1), 
    LRLR = c(Average_Excess_Return = 0.1, VaR = 3) 
  )
  
  calculate_composite_score <- function(normalized_return, normalized_var, weights) {
    weighted_score <- (normalized_return * weights['Average_Excess_Return']) -
      (normalized_var * weights['VaR'])
    return(weighted_score)
  }
  
  # Calculate the composite score for each risk profile
  data <- data %>%
    mutate(
      Score_HRHR = pmap_dbl(list(Normalized_Average_Excess_Return, Normalized_VaR), 
                            ~ calculate_composite_score(..., weights$HRHR)),
      Score_MRMR = pmap_dbl(list(Normalized_Average_Excess_Return, Normalized_VaR), 
                            ~ calculate_composite_score(..., weights$MRMR)),
      Score_LRLR = pmap_dbl(list(Normalized_Average_Excess_Return, Normalized_VaR), 
                            ~ calculate_composite_score(..., weights$LRLR))
    )
  
  data %>% select(Number_of_Rungs, Maturity, Investment_Schedule, Score_HRHR, Score_MRMR, Score_LRLR)
  return(data)
}


# Generate heatmap of all possible configurations scores for a given year
generate_config_heatmap <- function(year) {
  scores_data <- get_config_scores_annually(year)
  scores_data$Configuration_Character <- paste(scores_data$Number_of_Rungs, 
                                               scores_data$Maturity, 
                                               scores_data$Investment_Schedule, 
                                               sep="_")
  
  # Melt the data for heatmap plotting
  scores_melted <- melt(scores_data, id.vars = "Configuration_Character", 
                        measure.vars = c("Score_HRHR", "Score_MRMR", "Score_LRLR"))
  
  colnames(scores_melted) <- c("Configuration_Character", "Risk_Profile", "Score")
  scores_melted$Risk_Profile <- factor(scores_melted$Risk_Profile, 
                                       levels = c("Score_HRHR", "Score_MRMR", "Score_LRLR"),
                                       labels = c("HRHR", "MRMR", "LRLR"))
  
  # Plot the heatmap
  ggplot(scores_melted, aes(x = Risk_Profile, y = Configuration_Character, fill = Score)) +
    geom_tile() +  # Use geom_tile for heatmap
    scale_fill_gradient(low = "blue", high = "red") +
    labs(title = paste("Configuration Scores Heatmap", year),
         x = "Risk Profile",
         y = "Configuration",
         fill = "Score") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, vjust = 1),
          axis.text.y = element_text(size = 7)) 
}

# Get top/best configuration for each risk profile in a given year
get_top_config <- function(year) {
  scores_data <- get_config_scores_annually(year)
  top_configurations <- tibble(
    Risk_Profile = character(),
    Number_of_Rungs = integer(),
    Maturity = character(),
    Investment_Schedule = character(),
    Score = numeric()
  )
  
  risk_profiles <- c("HRHR", "MRMR", "LRLR")
  for (profile in risk_profiles) {
    score_column <- paste0("Score_", profile)
    top_config <- scores_data %>%
      filter(!!sym(score_column) == max(!!sym(score_column))) %>%
      select(
        Number_of_Rungs, 
        Maturity, 
        Investment_Schedule, 
        Score = !!sym(score_column)
      ) %>%
      slice(1) %>%
      mutate(Risk_Profile = profile)
    
    top_configurations <- bind_rows(top_configurations, top_config)
  }
  
  top_configurations <- top_configurations %>%
    slice(match(risk_profiles, Risk_Profile))
  
  return(top_configurations)
}