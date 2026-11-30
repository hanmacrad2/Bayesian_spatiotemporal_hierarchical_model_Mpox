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

#***********************************************************************************
#DATA PREP FOR MODEL
##***********************************************************************************
#TRYING adj_matrix_cities instead of adj_matrix; Tuesday April 1st 

#YEAR
year_trained = '2022_2023'
type_spatial = 'mobility_2019_'
train_data <- data_mpox_with_msm %>% filter(Year <= 2023)
#train_data <- data_mpox_with_msm %>% filter(Year == 2023) #2023 ONLY
future_data <- data_mpox_with_msm %>% filter(Year == 2024)

#ITERATE MODEL OVER WEEKS IN FUTURE/TEST DATA
i = 1
unique_weeks <- unique(future_data$Week_Number)
df_results_total <- data.frame()
file_results_all = "df_pred_mpox_results_all.rds"

for (week_num in unique_weeks) { #Predicting for Week week_num
  
  print(paste0('Week:', week_num))
  
  #**************************************
  #* DATA SPLIT
  
  #TRAINING DATA: Selected from train data and future data up to the week just before current week (predicting for current week)
  current_train_data <- bind_rows(
    train_data,
    future_data %>% filter(Week_Number < week_num)
  )
  
  
  #Previous week cases
  # prev_week_cases = current_train_data %>%
  #   filter(Week_Number == week_num-1) %>%
  #   select(Cases)
  # 
  # print(paste0('length of past_cases: ', length(prev_week_cases)))
  
  # 3. Get previous week Cases per Jurisdiction
  prev_week_cases <- current_train_data %>%
    filter(Week_Number == (week_num - 1)) %>%
    select(Jurisdiction, State_ID, Cases) %>%
    rename(prev_week_cases = Cases)
  
  #FUTURE DATA
  current_future_data <- future_data %>%
    filter(Week_Number == week_num) %>%
    mutate(Cases = NA) %>%
    select(-Ei) #REMOVE THE EXPECTATION FROM THE FUTURE CASES 
  
  # 4. Merge previous Cases into current_future_data
  current_future_data <- current_future_data %>%
    left_join(prev_week_cases, by = c("State_ID", "Jurisdiction")) %>%
    arrange(State_ID)
  
  print(current_future_data)
  
  #Ei: Use last week's expectation for the current week
  last_week_ei <- current_train_data %>%
    group_by(Jurisdiction) %>%
    filter(Week_Number == max(Week_Number)) %>% # Max Week_Number per Jurisdiction
    ungroup() %>%
    select(Jurisdiction, Ei, State_ID) %>%
    arrange(State_ID)
  
  # Merge Ei into current_future_data
  current_future_data <- left_join(current_future_data, last_week_ei, by = "State_ID")
  current_future_data <- current_future_data %>% arrange(State_ID)
  
  if(i == 1){
    #print('current_future_data')
    #print(head(current_future_data))
    #print(colnames(current_future_data))
    #print('last_week_ei')
    #print(head(last_week_ei))
    
  }
  #current_future_data <- current_future_data %>% rename(Ei = Ei.x)
  
  #**************************************
  #* MODEL FIT
  # --- 3. INLA Model Fitting ---
  
  hyper.bym <- list(prec.unstruct = list(param = c(0.001, 0.001)), prec.spatial = list(param = c(0.001, 0.001)))
  hyper.rw1 <- list(prec = list(param = c(0.001, 0.001)))
  hyper.iid <- list(prec = list(param = c(0.001, 0.001)))
  
  formula <- Cases ~ 1 +
    f(State_ID, model = "bym", graph = scaled_adj_cities, hyper = hyper.bym) +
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
  
  #*********************************************
  #PREDICTIONS  
  
  #LINEAR PREDICTOR EXTRACT: Extract predictions from sptial temporal model for 'future week'
  linear_predictor_future <- inla_res$summary.linear.predictor %>%
    as.data.frame() %>%
    filter(row_number() > nrow(current_train_data))
  
  #Combine current_future_data with linear_predictor_future
  current_future_data$row_num <- 1:nrow(current_future_data)
  linear_predictor_future$row_num <- 1:nrow(linear_predictor_future)
  
  #PREDICTION
  predicted_data <- current_future_data %>%
    left_join(linear_predictor_future, by = "row_num") %>%
    mutate(
      Predicted_Cases = exp(mean)*Ei, #THE LINEAR PREDICTOR IS THE LOG OF THE RELATIVE RISK ESTIMATED via the spatial temporal model 
      Lower_CI = exp(`0.025quant`)*Ei,
      Upper_CI = exp(`0.975quant`)*Ei,
      relative_risk = exp(mean)
    )
    
  # Remove the extra columns
  predicted_data <- predicted_data %>% select(-`0.025quant`, -`0.975quant`, -mean, -sd, -kld, -mode)
  predicted_data <- predicted_data %>% rename(Jurisdiction = Jurisdiction.x)
  
  #PREDICTED DATA
  predicted_data <- predicted_data %>%
    select(Week_Year, Week_Number, Year, Jurisdiction, Cases, Predicted_Cases, Lower_CI, Upper_CI,
           relative_risk, prev_week_cases) %>%
    rename(Observed_Cases = Cases)
  #(predicted_data)
  
  #APPEND TO DATAFRAME OF ALL RESULTS
  df_results_total <- rbind(df_results_total, predicted_data)
  
  saveRDS(df_results_total, paste0(RESULTS_FOLDER, file_results_all))
  
  #i = i + 1

}

# View combined results for ALL jurisdictions (optional)
print(df_results_total)

#OBSERVED CASES
data_preds_us <- left_join(df_results_total, future_data, by = c("Jurisdiction", "Week_Number"))
data_preds_us

#****************************
#CORRELATION: RELATIVE RISK VS PREV CASES

df_pred_sd = data_preds_us %>% filter(Jurisdiction == 'SanDiego')
df_pred_la = data_preds_us %>% filter(Jurisdiction == 'LA')

#CORRELATION
cor(df_pred_sd$relative_risk, df_pred_la$prev_week_cases)

#PLOT
# Combine into a single dataframe for easy plotting
df_plot <- data.frame(
  prev_cases_LA = df_pred_la$prev_week_cases,
  relative_risk_SD = df_pred_sd$relative_risk
)

# Plot
ggplot(df_plot, aes(x = prev_cases_LA, y = relative_risk_SD)) +
  geom_point(color = "blue", size = 2, alpha = 0.7) +
  geom_smooth(method = "lm", se = TRUE, color = "red") +  # Optional: add regression line
  labs(
    x = "Previous Week Cases in Los Angeles",
    y = "Relative Risk in San Diego (Current Week)",
    title = "Prev LA Cases vs. San Diego Relative Risk"
  ) +
  theme_minimal(base_size = 14)


#****************************
# PLOT BY JURISDICTION

# Step 1: Get the relative risk for San Diego for each week
san_diego_rr <- data_preds_us %>%
  filter(Jurisdiction == "SanDiego") %>%
  select(Week_Number, relative_risk)  # Assuming you have Week_Number to match across

# Step 2: Join relative risk for San Diego to the main dataset
data_preds_us2 <- data_preds_us %>%
  left_join(san_diego_rr, by = "Week_Number", suffix = c("", "_SanDiego"))

# Step 3: Calculate the correlation for each jurisdiction and check for constant values
correlations <- data_preds_us2 %>%
  filter(Jurisdiction != "SanDiego") %>%
  # Remove rows with NA in either prev_week_cases or relative_risk_SanDiego
  filter(!is.na(prev_week_cases) & !is.na(relative_risk_SanDiego)) %>%
  group_by(Jurisdiction) %>%
  summarise(
    # Calculate correlation only if there's variation in both variables
    correlation = ifelse(
      sd(prev_week_cases) > 0 & sd(relative_risk_SanDiego) > 0,
      cor(prev_week_cases, relative_risk_SanDiego, use = "complete.obs"),
      NA_real_  # If there's no variation, set correlation to NA
    )
  ) %>%
  filter(!is.na(correlation)) %>%  # Remove jurisdictions with NA correlation
  arrange(desc(correlation))  # Order by highest correlation first

# Reorder Jurisdiction based on correlations
data_preds_us2$Jurisdiction <- factor(data_preds_us2$Jurisdiction, 
                                     levels = correlations$Jurisdiction)

# Step 4: Create the plot
ggplot(data_preds_us2 %>% filter(Jurisdiction != "SanDiego"), aes(x = prev_week_cases)) +
  geom_point(aes(y = relative_risk_SanDiego, color = Jurisdiction), size = 1.5) +  # Scatter plot for correlation
  facet_wrap(~ Jurisdiction, scales = "free_y") +  # Facet by jurisdiction
  theme_minimal() +
  scale_color_manual(values = rainbow(length(unique(correlations$Jurisdiction)))) +  # Random colors for each jurisdiction
  labs(title = "Correlation between Previous Week Cases and Relative Risk for San Diego",
       x = "Previous Week Cases",
       y = "Relative Risk (San Diego)") +
  theme(strip.text.x = element_text(size = 8, face = "bold"),
        axis.text.x = element_text(size = 6),
        axis.text.y = element_text(size = 6),
        legend.position = "none")
# Step 3: Calculate the correlation for each jurisdiction
correlations <- data_preds_us2 %>%
  filter(Jurisdiction != "SanDiego") %>%
  group_by(Jurisdiction) %>%
  summarise(correlation = cor(prev_week_cases, relative_risk_SanDiego, use = "complete.obs")) %>%
  arrange(desc(correlation))  # Order by highest correlation first
s



#*************************
#SAVE
data_file_name = 'df_results_us_spatial_'
current_datetime_string <- format(Sys.time(), "%Y_%m_%d_%H_%M_%S_")
data_file_name = paste0(data_file_name, current_datetime_string, type_spatial, 'trained_', year_trained, '.rds')
data_file_name
saveRDS(data_preds_us, paste0(RESULTS_FOLDER, data_file_name))

#CSV
data_file_csv = 'df_results_us_spatial_'
data_file_csv = paste0(data_file_csv, current_datetime_string, type_spatial, 'trained_', year_trained, '.csv')
data_file_csv
write.csv(data_preds_us, paste0(RESULTS_FOLDER, data_file_csv))

#****************************
#* MEAN SQUARED ERROR
mse <- function(actual, predicted) {
  
  return(mean((actual - predicted)^2))
}

mse_result = mse(data_preds_us$Cases, data_preds_us$Predicted_Cases)
print(paste0('mse_result: ', mse_result))
rmse = sqrt(mse_result)
print(paste0('rmse: ', rmse)) #1.75


#******************************
#* EXTRACT SAN DIEGO
data_preds_us_mobility_2023 = data_preds_us





#****************************************************************************
# --- 4. Plots ---

#ORDER
# Calculate total cases per jurisdiction
jurisdiction_order <- data_mpox_with_msm %>%
  group_by(Jurisdiction) %>%
  summarise(Total_Cases = sum(Cases, na.rm = TRUE)) %>%
  arrange(desc(Total_Cases)) %>%
  pull(Jurisdiction)

# Reorder Jurisdiction in df_nn_forecast based on total cases
data_preds_us$Jurisdiction <- factor(data_preds_us$Jurisdiction, levels = jurisdiction_order)


#PLOT!
# Create facet plot with reordered jurisdictions
ggplot(data_preds_us, aes(x = Week_Number)) +
  # Actual cases (black line)
  geom_line(aes(y = Cases, color = "Actual Cases"), size = 0.8) +
  # Predicted cases (blue dashed line)
  geom_line(aes(y = Predicted_Cases, color = "Predicted Cases"), size = 0.8, linetype = "dashed") +
  # Facet by reordered Jurisdiction
  facet_wrap(~ Jurisdiction, scales = "free_y") +
  # Theme and labels
  theme_minimal() +
  scale_color_manual(values = c("Actual Cases" = "black", "Predicted Cases" = "blue")) +
  labs(title = "Bayesian Spatial temporal model - Forecasted vs Actual Cases of Mpox in 2024 - All U.S Jurisdictions. Iteratively trained on 2022, 2023 and 2024 Mpox data",
       x = "Week Number",
       y = "Number of Cases") +
  theme(strip.text.x = element_text(size = 8, face = "bold"),
        axis.text.x = element_text(size = 6),
        axis.text.y = element_text(size = 6),
        legend.position = "bottom")
