#BHST MODEL 2022

# Load required libraries
library(stringr)
library(dplyr)
library(ggplot2)
library(INLA)
library(viridis)
library(tidyr)  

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

#******************
#* 2022 DATA
#*****************

#2022 DATA
data_mpox_2022 = data_mpox_with_msm %>% filter(Year == 2022)

#********************************
#DATA PREP FOR MODEL
##********************************
#TRYING adj_matrix_cities instead of adj_matrix; Tuesday April 1st 

#YEAR
#year_trained = '2022_2023'
#type_spatial = 'mobility_2019_'

#TRAINING
TRAIN_WEEK = 7 #35 
train_data <- data_mpox_2022 %>% filter(Week_Number <= TRAIN_WEEK)
future_data  <- data_mpox_2022 %>% filter(Week_Number > TRAIN_WEEK)

#train_data <- data_mpox_with_msm %>% filter(Year == 2023) #2023 ONLY
#future_data <- data_mpox_with_msm %>% filter(Year == 2024)

#ITERATE MODEL OVER WEEKS IN FUTURE/TEST DATA
i = 1
unique_weeks <- unique(future_data$Week_Number)
df_results_total_2022 <- data.frame()
file_results_all = "df_pred_mpox_2022_week_7.rds"

for (week_num in unique_weeks) { #Predicting for Week week_num
  
  print(paste0('Week:', week_num))
  
  #**************************************
  #* DATA SPLIT
  
  #TRAINING DATA: Selected from train data and future data up to the week just before current week (predicting for current week)
  current_train_data <- bind_rows(
    train_data,
    future_data %>% filter(Week_Number < week_num)
  )
  
  #FUTURE DATA
  current_future_data <- future_data %>%
    filter(Week_Number == week_num) %>%
    mutate(Cases = NA) %>%
    select(-Ei) #REMOVE THE EXPECTATION FROM THE FUTURE CASES 
  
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
    print('current_future_data')
    print(head(current_future_data))
    print(colnames(current_future_data))
    print('last_week_ei')
    print(head(last_week_ei))
    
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
      Upper_CI = exp(`0.975quant`)*Ei
    )
  
  # Remove the extra columns
  predicted_data <- predicted_data %>% select(-`0.025quant`, -`0.975quant`, -mean, -sd, -kld, -mode)
  predicted_data <- predicted_data %>% rename(Jurisdiction = Jurisdiction.x)
  predicted_data <- predicted_data %>%
    select(Week_Year, Week_Number, Year, Jurisdiction, Cases, Predicted_Cases, Lower_CI, Upper_CI) %>%
    rename(Observed_Cases = Cases)
  print(predicted_data)
  
  #APPEND TO DATAFRAME OF ALL RESULTS
  df_results_total_2022 <- rbind(df_results_total_2022, predicted_data)
  
  saveRDS(df_results_total_2022, paste0(RESULTS_FOLDER, file_results_all))
  
  i = i + 1
}

# View combined results for ALL jurisdictions (optional)
print(df_results_total_2022)


#OBSERVED CASES
data_preds_us_2022_7 <- left_join(df_results_total_2022, future_data, by = c("Jurisdiction", "Week_Number"))
data_preds_us_2022_7


#****************************
#* MEAN SQUARED ERROR
mse <- function(actual, predicted) {
  
  return(mean((actual - predicted)^2))
}

mse_result_7 = mse(data_preds_us_2022_7$Cases, data_preds_us_2022_7$Predicted_Cases)
print(paste0('mse_result: ', mse_result_7))
rmse_7 = sqrt(mse_result_7)
print(paste0('rmse: ', rmse_7)) #1.75

#**********8
#SAVE
year_trained = '2022'
data_file_name = 'df_spatial_forecasts_'
current_datetime_string <- format(Sys.time(), "%Y_%m_%d_%H_%M_%S_")
data_file_name = paste0(data_file_name, current_datetime_string, 'trained_', year_trained, '.rds')
data_file_name
saveRDS(data_preds_us, paste0(RESULTS_FOLDER, data_file_name))

#CSV
data_file_csv = 'df_spatial_forecasts_'
data_file_csv = paste0(data_file_csv, current_datetime_string, 'trained_', year_trained, '.csv')
data_file_csv
write.csv(data_preds_us, paste0(RESULTS_FOLDER, data_file_csv))


#****************************************************************************
# --- 4. Plots ---

#ORDER
# Calculate total cases per jurisdiction
jurisdiction_order <- data_preds_us_2022_7 %>%
  group_by(Jurisdiction) %>%
  summarise(Total_Cases = sum(Cases, na.rm = TRUE)) %>%
  arrange(desc(Total_Cases)) %>%
  pull(Jurisdiction)

# Reorder Jurisdiction in df_nn_forecast based on total cases
data_preds_us_2022_7$Jurisdiction <- factor(data_preds_us_2022_7$Jurisdiction, levels = jurisdiction_order)


#PLOT COLOURED
ggplot(data_preds_us_2022_7, aes(x = Week_Number)) +
  geom_line(aes(y = Cases, color = Jurisdiction), size = 0.8) +
  geom_point(aes(y = Cases, color = Jurisdiction), size = 1.5) +
  
  geom_line(aes(y = Predicted_Cases, group = Jurisdiction), size = 0.8, linetype = "dashed", color = "black") +
  geom_point(aes(y = Predicted_Cases, group = Jurisdiction), size = 1.5, shape = 1, color = "black") +
  
  facet_wrap(~ Jurisdiction, scales = "free_y") +
  theme_minimal() +
  labs(
    title = "Bayesian Spatiotemporal Model - Forecasted vs Actual Cases of Mpox in 2022 - All U.S Jurisdictions",
    x = "Week Number",
    y = "Number of Cases"
  ) +
  theme(legend.position = "none")


#PLOT UNCOLOURED
ggplot(data_preds_us_2022, aes(x = Week_Number)) +
  # Actual cases (black line)
  geom_line(aes(y = Cases, color = Jurisdiction), size = 0.8) +
  geom_point(aes(y = Cases, color = Jurisdiction), size = 1.5) +   # <<< add points for actual cases
  
  # Predicted cases (blue dashed line)
  geom_line(aes(y = Predicted_Cases, color = "Predicted Cases"), size = 0.8, linetype = "dashed") +
  geom_point(aes(y = Predicted_Cases, color = "Predicted Cases"), size = 1.5, shape = 1) + # <<< add hollow points for predictions
  
  # Facet by Jurisdiction
  facet_wrap(~ Jurisdiction, scales = "free_y") +
  theme_minimal() +
  
  scale_color_manual(values = c("Actual Cases" = "black", "Predicted Cases" = "blue")) +
  
  labs(
    title = "Bayesian Spatiotemporal Model - Forecasted vs Actual Cases of Mpox in 2022 - All U.S Jurisdictions",
    x = "Week Number",
    y = "Number of Cases"
  ) +
  
  theme(
    strip.text.x = element_text(size = 8, face = "bold"),
    axis.text.x = element_text(size = 6),
    axis.text.y = element_text(size = 6),
    legend.position = "bottom"
  )

#****************************
#* SAN DIEGO
#****************************

#* MEAN SQUARED ERROR SAN DIEGO
mse <- function(actual, predicted) {
  
  return(mean((actual - predicted)^2))
}

data_preds_us_2022_7_sd = data_preds_us_2022_7 %>% filter(Jurisdiction == 'SanDiego')

mse_result_sd = mse(data_preds_us_2022_7_sd$Cases, data_preds_us_2022_7_sd$Predicted_Cases)
print(paste0('mse_result: ', mse_result_sd))
rmse_sd = sqrt(mse_result_sd)
print(paste0('rmse: ', rmse_sd)) #1.75

#PLOT SAN DIEGO FORECASTS
train_data_sd = train_data %>% filter(Jurisdiction == 'SanDiego')

#************
#PLOT

# Label training and test data
train_sd_cases <- train_data_sd %>% mutate(Type = "Training")
forecast_sd_cases <- data_preds_us_2022_7_sd %>% mutate(Type = "Test")

# Combine into one plot_data frame
plot_data <- bind_rows(train_sd_cases, forecast_sd_cases)

# Plot
forecast_sd_cases$Type <- "Forecast"
ggplot(plot_data, aes(x = Week_Number, y = Cases, color = Type)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  geom_line(data = forecast_sd_cases, aes(x = Week_Number, y = Predicted_Cases,  color = Type), 
           size = 1, linetype = "dashed") +
  scale_color_manual(values = c("Training" = "blue", "Test" = "black","Forecast" = "red")) +
  labs(
    title = "Forecasts for Mpox in San Diego County 2022 using a Bayesian Hierarchical Spatiotemporal model trained on 7 weeks of Mpox Cases across 56 U.S Jurisdictions",
    x = "Week Number (2022)",
    y = "Cases"
  ) + scale_x_continuous(
    breaks = c(1, 6, 11, 16, 21, 26, 31),     # Choose Week_Numbers that match months (you can adjust)
    labels = c("June", "July", "Aug", "Sept", "Oct", "Nov", "Dec")
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 15, face = "bold"),     # Title size
    axis.title = element_text(size = 14),                    # Axis title size
    axis.text = element_text(size = 12),                     # Axis numbers size
    strip.text = element_text(size = 12, face = "bold"),     # Facet labels
    legend.text = element_text(size = 12),    # Legend labels size
    legend.title = element_text(size = 13)    # Legend title size (if you have one)
  ) +
  geom_vline(xintercept = 7.5, linetype = "dashed", color = "black") +  # forecast starts
  annotate("text", x = 8, y = max(plot_data$Cases, na.rm = TRUE), label = "Forecast Starts", 
           hjust = 0, vjust = -1)


#**********************
#* TOP JURISDICTIONS (TOP 17)
# Get top 17 jurisdictions
top_17_jurisdictions <- jurisdiction_order[1:17]

# Filter data_preds_us_2022_7 to only these jurisdictions
df_top_17_2022 <- data_preds_us_2022_7 %>%
  filter(Jurisdiction %in% top_17_jurisdictions) %>%
  mutate(Jurisdiction = factor(Jurisdiction, levels = top_17_jurisdictions))

mse_result_17 = mse(df_top_17_2022$Cases, df_top_17_2022$Predicted_Cases)
print(paste0('mse_result: ', mse_result_17))
rmse_17 = sqrt(mse_result_17)
print(paste0('rmse: ', rmse_17)) #1.75
