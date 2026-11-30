# Load required libraries
library(stringr)
library(dplyr)
library(ggplot2)
library(INLA)
library(viridis)
library(forecast) # For the acf function

#DATA
DATA_FINAL_FOLDER <- "C:/Users/h2cra/OneDrive/Documents/UCSD/PROJECTS/Project_2_Mpox/Data/Data_final/"
RESULTS_FOLDER = "C:/Users/h2cra/OneDrive/Documents/UCSD/PROJECTS/Project_2_Mpox/Data/Results/"

#LOAD FORMATTED DATA
data_file_name = 'data_mpox_with_msm.rds'
data_mpox_with_msm = readRDS(paste0(DATA_FINAL_FOLDER, data_file_name))

# --- 1. Data Preparation ---

# Ensure Week_Number is sorted correctly
data_mpox_with_msm <- data_mpox_with_msm %>%
  arrange(Week_Number)

data_mpox_with_msm$Week_Number1 <- data_mpox_with_msm$Week_Number
data_mpox_with_msm$State_ID_Week_Number <- interaction(data_mpox_with_msm$State_ID, data_mpox_with_msm$Week_Number)

#********************************
#DATA PREP FOR MODEL
##********************************
#TRYING adj_matrix_cities instead of adj_matrix; Tuesday April 1st

#YEAR
year_trained = '2022_2023'
type_spatial = 'mobility_2019_'
train_data <- data_mpox_with_msm %>% filter(Year <= 2023)
#train_data <- data_mpox_with_msm %>% filter(Year == 2023) #2023 ONLY
future_data <- data_mpox_with_msm %>% filter(Year == 2024)

# --- 2. Calculate and Summarize ACF Across Jurisdictions ---
# --- 2. Calculate Number of Significant Lags Across Jurisdictions ---
calculate_significant_lags <- function(data, lag_max = 20, alpha = 0.05) {
  unique_jurisdictions <- unique(data$Jurisdiction)
  significant_lags <- list()
  n_obs_threshold <- 10 # Minimum number of observations to calculate ACF reliably
  
  for (jurisdiction in unique_jurisdictions) {
    cases_ts <- ts(data$Cases[data$Jurisdiction == jurisdiction])
    n_obs <- length(cases_ts)
    if (n_obs > n_obs_threshold) {
      acf_result <- acf(cases_ts, plot = FALSE, lag.max = lag_max)
      acf_values <- acf_result$acf[-1] # Exclude lag 0
      # Approximate significance threshold (Bartlett's formula for white noise)
      threshold <- qnorm((1 - alpha / 2)) / sqrt(n_obs)
      significant_lags[[jurisdiction]] <- which(abs(acf_values) > threshold)
    } else {
      significant_lags[[jurisdiction]] <- integer(0) # No significant lags if not enough data
    }
  }
  return(significant_lags)
}

significant_lags_list <- calculate_significant_lags(train_data)

# Calculate the number of significant lags for each jurisdiction
num_significant_lags <- sapply(significant_lags_list, length)

# Calculate the mean number of significant lags
mean_significant_lags <- mean(num_significant_lags)

# Find the maximum number of significant lags and the jurisdictions with that maximum
max_significant_lags <- max(num_significant_lags)
jurisdictions_with_max_lags <- names(num_significant_lags[num_significant_lags == max_significant_lags])

# Print the results
cat("Number of significant lags for each jurisdiction:\n") 
print(num_significant_lags)
cat("\nMean number of significant lags across jurisdictions:", mean_significant_lags, "\n")
cat("Maximum number of significant lags found:", max)

#OUTPUT
#BASED ON STATE-LEVEL LAGS; CHOOSING 8 FOR THE MODEL!


#PLOT
# Create a function to plot ACF for each jurisdiction
plot_acf_jurisdiction <- function(data) {
  unique_jurisdictions <- unique(data$Jurisdiction)
  for (jurisdiction in unique_jurisdictions) {
    cases_ts <- ts(data$Cases[data$Jurisdiction == jurisdiction])
    acf_result <- acf(cases_ts, main = paste("ACF for", jurisdiction), lag.max = 20) # Adjust lag.max as needed
  }
}

# Run the ACF plot function on your training data
plot_acf_jurisdiction(train_data)