#**************************
#* RISK CLASSIFICATION:
#* WHEN 0 IS SELECTED AS A CATEGORY, ACCURACY == 71% (vs 85% when it is not)
#BINOMIAL MODEL: PROBABILITY OF SUCCESS!!
#The binomial model calculates the probability of an event happening; i.e an observation belonging to a specific risk level.
#The probability of each observation being in a specific risk category.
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
#ADJACENCY MATRIX
file_name = 'adj_matrix_w_cities_name_correct.rds'
average_matrix_with_cities = readRDS(paste0(DATA_FINAL_FOLDER, file_name))
scaled_adj_cities <- average_matrix_with_cities/ rowSums(average_matrix_with_cities)
# --- 1. Data Preparation ---
# Ensure Week_Number is sorted correctly
data_mpox_with_msm <- data_mpox_with_msm %>%
  arrange(Week_Number)
data_mpox_with_msm$Week_Number1 <- data_mpox_with_msm$Week_Number
data_mpox_with_msm$State_ID_Week_Number <- interaction(data_mpox_with_msm$State_ID, data_mpox_with_msm$Week_Number)

#CASES PER 100K #NB (AND CASES PER 100K)
#CASES PER 100K #NB (AND CASES PER 100K)
data_mpox_with_msm_risk <- data_mpox_with_msm %>%
  mutate(
    Risk_Category = case_when(
      Cases < 2 ~ "Very_Low",
      Cases < 5 ~ "Low",
      Cases < 12 ~ "Medium",
      Cases < 20 ~ "Med_High", #Changed here
      Cases < 40 ~ "High",
      TRUE ~ "Very_High"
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
file_results_all = "df_pred_mpox_results_all_risk_classification_no_risk.rds"
#*****************************
#* MODEL
#* ***************************
# Define hyperparameters once
hyper.bym <- list(
  prec.unstruct = list(param = c(0.001, 0.001)),
  prec.spatial = list(param = c(0.001, 0.001))
)
hyper.rw1 <- list(
  prec = list(param = c(0.001, 0.001))
)
hyper.iid <- list(
  prec = list(param = c(0.001, 0.001))
)
# List of risk levels (example: low, medium, high)
risk_levels <- levels(data_mpox_with_msm_risk$Risk_Category) # Define here
# Initialize storage for all predictions
df_results_total <- data.frame()
file_results_all <- "df_pred_mpox_results_all_risk_classify_horizon.rds"
# Weeks to iterate
unique_weeks <- unique(future_data$Week_Number)
max_prediction_horizon <- 3  # Predict up to 3 weeks ahead
# ---- Loop over future weeks ----
for (week_num in unique_weeks) {
  print(paste0('Week: ', week_num))
  #**************************************
  # 1. DATA SPLIT
  # Current training data (up to previous week)
  current_train_data <- bind_rows(
    train_data,
    future_data %>% filter(Week_Number < week_num)
  )
  # Current future data (for the prediction horizon)
  current_future_data <- future_data %>%
    filter(Week_Number >= week_num, Week_Number <= week_num + max_prediction_horizon - 1) %>% #Changed to predict for a range of weeks
    mutate(Cases = NA) %>%
    select(-Ei) # Removing expectation if needed
  # Combine train + current future for model fitting
  model_data <- bind_rows(current_train_data, current_future_data)
  # Create binary variables for each risk category
  for (level in risk_levels) {
    model_data[[paste0("binary_", level)]] <- ifelse(model_data$Risk_Category == level, 1, 0)
  }
  #**************************************
  # 2. FIT BINOMIAL MODELS (ONE FOR EACH RISK LEVEL)
  # Build formulas
  formulas <- lapply(risk_levels, function(level) {
    reformulate(
      termlabels = c(
        "1",
        "f(State_ID, model = 'bym', graph = scaled_adj_cities, hyper = hyper.bym)",
        "f(Week_Number, model = 'rw1', hyper = hyper.rw1)",
        "f(Week_Number1, model = 'iid', hyper = hyper.iid)",
        "f(State_ID_Week_Number, model = 'iid', hyper = hyper.iid)"
      ),
      response = paste0("binary_", level)
    )
  })
  # Run models
  inla_results <- lapply(formulas, function(formula) {
    tryCatch(
      {
        inla(
          formula,
          family = "binomial",
          data = model_data,
          control.predictor = list(compute = TRUE, link = 1),
          control.compute = list(return.marginals.predictor = TRUE),
          control.inla = list(strategy = "adaptive", int.strategy = "eb") # Add these
        )
      },
      error = function(e) {
        # Print the error message
        cat("INLA Error:", conditionMessage(e), "\n")
        # Return NULL in case of error, so the rest of the code can continue
        return(NULL)
      }
    )
  })
  #**************************************
  # 3. COLLECT PREDICTIONS
  # Extract predicted probabilities for the current future data
  df_predictions_week <- current_future_data %>% # Changed to current_future_data
    select(Jurisdiction, State_ID, Week_Number) %>%
    mutate(Week_Predicted = week_num) # Keep track of the starting week
  for (k in seq_along(risk_levels)) {
    risk_level <- risk_levels[k]
    res <- inla_results[[k]]
    if (!is.null(res)) { # <--- Check if res is not NULL
      # Get predicted probabilities
      preds <- res$summary.fitted.values$mean[
        (nrow(current_train_data) + 1):(nrow(current_train_data) + nrow(current_future_data)) #Changed here
      ]
      df_predictions_week[[paste0("pred_binary_", risk_level)]] <- preds
    } else {
      df_predictions_week[[paste0("pred_binary_", risk_level)]] <- NA
      cat(paste0("Skipping week ", week_num, " and risk level ", risk_level, " due to INLA error.\n"))
    }
  }
  # Combine results
  df_results_total <- bind_rows(df_results_total, df_predictions_week)
} # END LOOP
# Optionally: save results
saveRDS(df_results_total, paste0(RESULTS_FOLDER, file_results_all))
# View combined results for ALL jurisdictions (optional)
print(df_results_total)

#****************************
#PREDICTED RISK LEVELS
# Get risk levels
risk_levels <- levels(data_mpox_with_msm_risk$Risk_Category)
# Extract prediction columns
pred_cols <- paste0("pred_binary_", risk_levels)
# Assign the risk category with the highest probability
df_results_total$Predicted_Risk_Category <- risk_levels[max.col(df_results_total[, pred_cols])]
#JOIN -CHECK THIS JOIN
data_preds_us_3 <- left_join(df_results_total, future_data, by = c("Jurisdiction", "Week_Number")) #changed join
# View the joined data
head(data_preds_us_3)


#****************************
#* CONFUSION MATRIX
# Create a separate confusion matrix for each prediction week
for (i in 1:max_prediction_horizon) {
  week_to_evaluate <- unique_weeks + (i - 1)  # Get the week number for this prediction horizon
  data_preds_at_horizon <- data_preds_us_3 %>% filter(Week_Number == week_to_evaluate)
  if (nrow(data_preds_at_horizon) > 0) {
    print(paste0("Confusion Matrix for Week ", week_to_evaluate))
    print(confusionMatrix(factor(data_preds_at_horizon$Predicted_Risk_Category), factor(data_preds_at_horizon$Risk_Category)))
  } else {
    print(paste0("No data to evaluate for Week ", week_to_evaluate))
  }
}
#SAVE
file_results_all = 'data_preds_us_class_risk_Cases_no_risk_added.rds'
saveRDS(data_preds_us_3, paste0(RESULTS_FOLDER, file_results_all))
#CLASS BREAKDOWN
# Get the class breakdown for the original model
table(data_preds_us_3$Risk_Category)
