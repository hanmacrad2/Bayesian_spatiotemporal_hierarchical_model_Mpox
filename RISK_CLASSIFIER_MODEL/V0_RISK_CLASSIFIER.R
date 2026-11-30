#RISK CATEGORY MODEL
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


#RISK
# 1. Calculate incidence rate per 100,000
data_mpox_with_msm_risk <- data_mpox_with_msm %>%
  mutate(
    Cases_Per_100k = (Cases/MSM_Population)*100000
  )

# 2. Define Risk Categories based on Rates

#CASES PER 100K
data_mpox_with_msm_risk <- data_mpox_with_msm_risk %>%
  mutate(
    Cases_Per_100k = (Cases / MSM_Population) * 100000,  # calculate rate
    Risk_Category = case_when(
      Cases_Per_100k < 1 ~ "Very Low",
      Cases_Per_100k < 5 ~ "Low",
      Cases_Per_100k < 12 ~ "Medium",
      Cases_Per_100k < 20 ~ "Med-High",
      Cases_Per_100k < 40 ~ "High",
      TRUE ~ "Very High"
    )
  )


# Make sure Risk_Category is a factor
data_mpox_with_msm$Risk_Category <- factor(
  data_mpox_with_msm$Risk_Category,
  levels = c("Very Low", "Low", "Medium", "Med-High", "High"),
  ordered = TRUE
)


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
  
  #RISK MODEL
  # Example ordinal model
  risk_model <- inla(
    Risk_Category ~ some_covariates + f(State_ID, model = "iid"),
    family = "ordinal",
    data = data_mpox_with_msm,
    control.compute = list(dic = TRUE, waic = TRUE)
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
  df_results_total <- rbind(df_results_total, predicted_data)
  
  saveRDS(df_results_total, paste0(RESULTS_FOLDER, file_results_all))
  
  i = i + 1
}

# View combined results for ALL jurisdictions (optional)
print(df_results_total)


#OBSERVED CASES
data_preds_us <- left_join(df_results_total, future_data, by = c("Jurisdiction", "Week_Number"))
data_preds_us


#VERSION 2 (CATEEGORICAL; BUT NOT A CATEGORY IN INLA);
# Load required libraries
library(stringr)
library(dplyr)
library(ggplot2)
library(INLA)
library(viridis)
library(caret) # For confusionMatrix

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

#CASES PER 100K
data_mpox_with_msm_risk <- data_mpox_with_msm %>%
  mutate(
    Cases_Per_100k = (Cases / MSM_Population) * 100000,  # calculate rate
    Risk_Category = case_when(
      Cases_Per_100k < 1 ~ "Very Low",
      Cases_Per_100k < 5 ~ "Low",
      Cases_Per_100k < 12 ~ "Medium",
      Cases_Per_100k < 20 ~ "Med-High",
      Cases_Per_100k < 40 ~ "High",
      TRUE ~ "Very High"
    )
  )

# Convert Risk_Category to factor
data_mpox_with_msm_risk$Risk_Category <- as.factor(data_mpox_with_msm_risk$Risk_Category)

#********************************
#DATA PREP FOR MODEL
##********************************
#TRYING adj_matrix_cities instead of adj_matrix; Tuesday April 1st 

#YEAR
year_trained = '2022_2023'
type_spatial = 'mobility_2019_'
train_data <- data_mpox_with_msm_risk %>% filter(Year <= 2023)
future_data <- data_mpox_with_msm_risk %>% filter(Year == 2024)

#ITERATE MODEL OVER WEEKS IN FUTURE/TEST DATA
i = 1
unique_weeks <- unique(future_data$Week_Number)
df_results_total <- data.frame()
file_results_all = "df_pred_mpox_results_all_risk_classification.rds"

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
  
  #Ei: Use last week's expectation for the current week. (Not using, but keeping for now)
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
  
  #**************************************
  #* MODEL FIT
  # --- 3. INLA Model Fitting ---
  
  hyper.bym <- list(prec.unstruct = list(param = c(0.001, 0.001)), prec.spatial = list(param = c(0.001, 0.001)))
  hyper.rw1 <- list(prec = list(param = c(0.001, 0.001)))
  hyper.iid <- list(prec = list(param = c(0.001, 0.001)))
  
  formula <- Risk_Category ~ 1 +
    f(State_ID, model = "bym", graph = scaled_adj_cities, hyper = hyper.bym) +
    f(Week_Number, model = "rw1", hyper = hyper.rw1) +
    f(Week_Number1, model = "iid", hyper = hyper.iid) +
    f(State_ID_Week_Number, model = "iid", hyper = hyper.iid)
  
  inla_res <- inla(
    formula,
    family = "cumulative", 
    data = bind_rows(current_train_data, current_future_data),
    control.predictor = list(compute = TRUE, link = 1),
    control.compute = list(return.marginals.predictor = TRUE)
  )
  
  #*********************************************
  #PREDICTIONS  
  
  #LINEAR PREDICTOR EXTRACT: Extract predictions from spatial temporal model for 'future week'
  linear_predictor_future <- inla_res$summary.linear.predictor %>%
    as.data.frame() %>%
    filter(row_number() > nrow(current_train_data))
  
  #Combine current_future_data with linear_predictor_future
  current_future_data$row_num <- 1:nrow(current_future_data)
  linear_predictor_future$row_num <- 1:nrow(linear_predictor_future)
  
  #PREDICTION
  predicted_data <- current_future_data %>%
    left_join(linear_predictor_future, by = "row_num")
  
  #Extract Probabilities for cumulative family and then derive individual probabilities.
  
  prob_cols <- grep("0.5quant", colnames(predicted_data), value = TRUE) #extract the median probabilities.
  
  probabilities = predicted_data[,prob_cols]
  
  #Calculate individual probabilities
  individual_probabilities = cbind(probabilities[,1], probabilities[,2]-probabilities[,1], probabilities[,3]-probabilities[,2], probabilities[,4]-probabilities[,3], probabilities[,5]-probabilities[,4], 1-probabilities[,5])
  
  #Assign category based on highest probability
  predicted_category = apply(individual_probabilities,1,which.max)
  predicted_data$Predicted_Risk_Category <- levels(data_mpox_with_msm_risk$Risk_Category)[predicted_category]
  
  predicted_data <- predicted_data %>%
    select(Week_Year, Week_Number, Year, Jurisdiction, Risk_Category, Predicted_Risk_Category) %>%
    rename(Observed_Risk_Category = Risk_Category)
  
  print(predicted_data)
  
  #APPEND TO DATAFRAME OF ALL RESULTS
  df_results_total <- rbind(df_results_total, predicted_data)
  
  saveRDS(df_results_total, paste0(RESULTS_FOLDER, file_results_all))
  
  i = i + 1
}

# View combined results for ALL jurisdictions (optional)
print(df_results_total)

#OBSERVED CASES
data_preds_us <- left_join(df_results_total, future_data, by = c("Jurisdiction", "Week_Number"))

#****************************
#* CONFUSION MATRIX
confusionMatrix(factor(data_preds_us$Predicted_Risk_Category), factor(data_preds_us$Observed_Risk_Category))

#***************
#SAVE
data_file_name = 'df_results_us_risk_spatial_'
current_datetime_string <- format(Sys.time(), "%Y_%m_%d_%H_%M_%S_")
data_file_name = paste0(data_file_name, current_datetime_string, type_spatial, 'trained_', year_trained, '.rds')
data_file_name
saveRDS(data_preds_us, paste0(RESULTS_FOLDER, data_file_name))

#CSV
data_file_csv = 'df_results_us_risk_spatial_'
data_file_csv = paste0(data_file_csv, current_datetime_string, type_spatial, 'trained_', year_trained, '.csv')
data_file_csv
write.csv(data_preds_us, paste0(RESULTS_FOLDER, data_file_csv))