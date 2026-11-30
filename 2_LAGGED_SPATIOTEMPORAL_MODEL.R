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

# --- 2. Create Lagged Variables (8 Lags) ---
num_lags <- 8

create_lagged_variables <- function(data, n_lags) {
  data %>%
    group_by(Jurisdiction) %>%
    arrange(Week_Number) %>%
    mutate(across(Cases,
                  .fns = map(1:n_lags, ~ function(x) lag(x, n = .x)),
                  .names = paste0("Cases_Lag", 1:n_lags))) %>%
    ungroup()
}

create_lagged_variables <- function(data, n_lags) {
  data %>%
    group_by(Jurisdiction) %>%
    arrange(Year, Week_Number, .by_group = TRUE) %>%
    {
      lagged_df <- .
      for (i in 1:n_lags) {
        lagged_df <- lagged_df %>%
          mutate(!!paste0("Cases_Lag", i) := lag(Cases, i))
      }
      lagged_df
    } %>%
    ungroup()
}

#ADD LAGS
train_data_lagged <- create_lagged_variables(train_data, num_lags)
future_data_lagged <- create_lagged_variables(future_data, num_lags)

# Handle NA values introduced by lagging (replace with 0 or an appropriate value)
handle_na_lags <- function(data, n_lags) {
  for (i in 1:n_lags) {
    lag_col <- paste0("Cases_Lag", i)
    if (lag_col %in% colnames(data)) {
      data <- mutate(data, !!lag_col := ifelse(is.na(!!sym(lag_col)), 0, !!sym(lag_col)))
    }
  }
  return(data)
}

train_data_lagged <- handle_na_lags(train_data_lagged, num_lags)
future_data_lagged <- handle_na_lags(future_data_lagged, num_lags)


#ITERATE MODEL OVER WEEKS IN FUTURE/TEST DATA
i = 1
unique_weeks <- unique(future_data$Week_Number)
df_results_total <- data.frame()
file_results_all = "df_pred_mpox_results_all_with_8_lags.rds" # Updated filename

for (week_num in unique_weeks) {
  
  print(paste0('Week:', week_num))
  
  #**************************************
  #* DATA SPLIT
  
  #TRAINING DATA: Selected from train data and future data up to the week just before current week
  current_train_data <- bind_rows(
    train_data_lagged,
    future_data_lagged %>% filter(Week_Number < week_num)
  )
  
  #FUTURE DATA
  current_future_data <- future_data_lagged %>%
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
  
  # Construct the formula with lagged variables
  lag_terms <- paste0("Cases_Lag", 1:num_lags, collapse = " + ")
  formula_str <- paste0(
    "Cases ~ 1 + ",
    lag_terms, " + ",
    "f(State_ID, model = \"bym\", graph = scaled_adj_cities, hyper = hyper.bym) + ",
    "f(Week_Number, model = \"rw1\", hyper = hyper.rw1) + ",
    "f(Week_Number1, model = \"iid\", hyper = hyper.iid) + ",
    "f(State_ID_Week_Number, model = \"iid\", hyper = hyper.iid)"
  )
  formula <- as.formula(formula_str)
  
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
    select(Week_Year, Week_Number, Year, Jurisdiction, Cases, Predicted_Cases, Lower_CI, Upper_CI, starts_with("Cases_Lag")) %>% # Keep lagged variables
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
data_preds_us_lags <- left_join(df_results_total, future_data, by = c("Jurisdiction", "Week_Number"))
head(data_preds_us_lags)

#MSE
#****************************
#* MEAN SQUARED ERROR
mse <- function(actual, predicted) {
  
  return(mean((actual - predicted)^2))
}

mse_result = mse(data_preds_us_lags$Cases, data_preds_us_lags$Predicted_Cases)
print(paste0('mse_result: ', mse_result))
rmse = sqrt(mse_result)
print(paste0('rmse: ', rmse)) #1.75

