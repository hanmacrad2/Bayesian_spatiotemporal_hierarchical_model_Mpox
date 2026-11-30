# Load required libraries
library(stringr)
library(dplyr)
library(ggplot2)
library(INLA)
library(viridis)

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

# Split data into training (<= 2023) and future (2024)
train_data <- data_mpox_with_msm %>% filter(Year <= 2023)
future_data <- data_mpox_with_msm %>% filter(Year == 2024)

# Extract San Diego data for reference
df_san_diego_cases <- future_data %>% filter(Jurisdiction == "SanDiego")
san_diego_state_id <- df_san_diego_cases$State_ID[1]

# Initialize a dataframe to store results for San Diego ONLY
results_df_sd <- data.frame()

# --- 2. Iterative Weekly Prediction Loop ---
file_results_sd = "df_pred_mpox_results_sd.rds"

# Get a unique list of week numbers in 2024.
unique_weeks <- unique(future_data$Week_Number)

for (week_num in unique_weeks) {
  
  print(paste0('Week:', week_num))
  
  # Select training data up to the current week
  current_train_data <- bind_rows(
    train_data,
    future_data %>% filter(Week_Number < week_num)
  )
  
  # Select the future week to predict for San Diego ONLY
  current_future_data <- future_data %>%
    filter(Week_Number == week_num, Jurisdiction == "SanDiego") %>%
    mutate(Cases = NA)
  
  # Initialize Ei for the current forecast week
  last_week_ei <- current_train_data %>%
    filter(Jurisdiction == "SanDiego") %>%
    filter(Week_Number == max(current_train_data$Week_Number[current_train_data$Jurisdiction == "SanDiego"])) %>%
    pull(Ei)
  
  print(paste0('last_week_ei: ', last_week_ei))
  
  # Set Ei for the current forecast week
  current_future_data$Ei <- last_week_ei
  
  # --- 3. INLA Model Fitting ---
  
  hyper.bym <- list(prec.unstruct = list(param = c(0.001, 0.001)), prec.spatial = list(param = c(0.001, 0.001)))
  hyper.rw1 <- list(prec = list(param = c(0.001, 0.001)))
  hyper.iid <- list(prec = list(param = c(0.001, 0.001)))
  
  formula <- Cases ~ 1 +
    f(State_ID, model = "bym", graph = adj_matrix, hyper = hyper.bym) +
    f(Week_Number, model = "rw1", hyper = hyper.rw1) +
    f(Week_Number1, model = "iid", hyper = hyper.iid) +
    f(State_ID_Week_Number, model = "iid", hyper = hyper.iid)
  
  inla_res <- inla(
    formula,
    family = "poisson",
    data = bind_rows(current_train_data, current_future_data),
    E = Ei,
    control.predictor = list(compute = TRUE, link = 1),
    control.compute = list(return.marginals.predictor = TRUE)
  )
  
  # Extract prediction for the current week
  linear_predictor_future <- inla_res$summary.linear.predictor %>%
    as.data.frame() %>%
    filter(row_number() == nrow(current_train_data) + 1)
  
  predicted_cases <- exp(linear_predictor_future$mean) * current_future_data$Ei
  lower_ci <- exp(linear_predictor_future$`0.025quant`) * current_future_data$Ei
  upper_ci <- exp(linear_predictor_future$`0.975quant`) * current_future_data$Ei
  
  # Store results for San Diego ONLY
  current_results_sd <- data.frame(
    Week_Year = current_future_data$Week_Year,
    Week_Number = current_future_data$Week_Number,
    Year = current_future_data$Year,
    Observed_Cases = current_future_data$Cases,
    Predicted_Cases = predicted_cases,
    Lower_CI = lower_ci,
    Upper_CI = upper_ci
  )
  
  # Print results to console
  print(current_results_sd)
  
  # Append to combined results for San Diego ONLY
  results_df_sd <- rbind(results_df_sd, current_results_sd)
  
  # Save results for San Diego ONLY to an RDS file
  saveRDS(results_df_sd, paste0(RESULTS_FOLDER, file_results_sd))
  
  #NO TRAIN DATA UPDATE
}

# View combined results for San Diego ONLY (optional)
print(results_df_sd)

#OBSERVED CASES
df_sd_2024 <- future_data %>% filter(Jurisdiction == "SanDiego")
Observed_Cases = df_sd_2024$Cases
results_df_sd$Observed_Cases = Observed_Cases

# --- 4. Plots (Optional) ---
# Plot San Diego, observed vs predicted with CI
ggplot(results_df_sd %>% arrange(Week_Number), aes(x = Week_Number, group = 1)) +
  geom_line(color = "black", size = 1, aes(y = Observed_Cases), linetype = "solid") +
  geom_line(color = "blue", size = 1, aes(y = Predicted_Cases), linetype = "dashed") +
  geom_ribbon(aes(ymin = Lower_CI, ymax = Upper_CI), fill = "lightblue", alpha = 0.3) +
  theme_minimal(base_size = 14) +
  labs(title = "Predicted vs. Observed Mpox Cases in San Diego, 2024 with 95% CI", x = "Week Number (2024)", y = "Cases")