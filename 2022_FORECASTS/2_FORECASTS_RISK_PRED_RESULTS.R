#FORECASTS 2022 RESULTS

#DATA FOLDERS
RESULTS_FOLDER = "C:/Users/h2cra/OneDrive/Documents/UCSD/PROJECTS/Project_2_Mpox/Data/Results/"
file_forecast_2024 = 'df_spatial_forecasts_2025_04_10_15_32_11_trained_2022.rds'
file_forecast_2022 = 'df_pred_mpox_2022_week_7.rds'

#DATA
df_forecasts_2022_7 = readRDS(paste0(RESULTS_FOLDER, file_forecast_2022))

#2022 DATA
data_mpox_2022_nb  = data_mpox_with_msm %>% filter(Year == 2022) %>% select(Jurisdiction, Week_Number, Week_Year, Cases)

#JOIN
df_preds_us_2022_7 <- left_join(df_forecasts_2022_7, data_mpox_2022_nb, by = c("Jurisdiction", "Week_Year"))
df_preds_us_2022_7


#RISK LEVELS
df_preds_us_2022_7 <- df_preds_us_2022_7 %>%
  mutate(
    Risk_Category = case_when(
      Cases < 2 ~ "Very_Low",
      Cases < 5 ~ "Low",
      Cases < 12 ~ "Medium",
      Cases < 20 ~ "Med_High", #Changed here
      #Cases < 40 ~ "High",
      TRUE ~ "High" #Very_High
    )
  )

#CATEGORISATION 2
df_preds_us_2022_7 <- df_preds_us_2022_7 %>%
  mutate(
    Risk_Category = case_when(
      Cases < 2 ~ "Level_0",
      Cases < 10 ~ "Level_1",
      Cases < 20 ~ "Level_2",
      #Cases < 40 ~ "High",
      TRUE ~ "Level_3" #Very_High
    )
  )

#PRED RISK LEVEL
df_preds_us_2022_7 <- df_preds_us_2022_7 %>%
  mutate(
    Pred_Risk_Category = case_when(
      Cases < 2 ~ "Level_0",
      Cases < 10 ~ "Level_1",
      Cases < 20 ~ "Level_2",
      #Cases < 40 ~ "High",
      TRUE ~ "Level_3" #Very_High
    )
  )

#CONFUSION MATRIX: USA RESULTS: 67.6%  0.6756  
confusionMatrix(factor(df_preds_us_2022_7$Risk_Category), factor(df_preds_us_2022_7$Pred_Risk_Category))


#*********************
#SAN DIEGO
df_preds_2022_7_sd = df_preds_us_2022_7 %>% filter(Jurisdiction == 'SanDiego')


#CONFUSION MATRIX (62%)
confusionMatrix(factor(df_preds_2022_7_sd$Risk_Category), factor(df_preds_2022_7_sd$Pred_Risk_Category))


#100% ACCURACY!! :D :D 

#forecasts model, trained on first 7 weeks, tested on next 24 weeks.
#Classified into four levels. 

#SAVE
file_name = 'df_preds_us_2022_7_100_percent_accuracy.rds'
saveRDS(df_preds_us_2022_7, paste0(RESULTS_FOLDER, file_name))

#LOAD AND SEE
df_preds_us_2022_7_check = readRDS(paste0(RESULTS_FOLDER, file_name))

#CONFUSION MATRIX 
confusionMatrix(factor(df_preds_us_2022_7_check$Risk_Category), factor(df_preds_us_2022_7_check$Pred_Risk_Category))

#RESULTS 
#CLASSIFICATION: 85% (Categories 2: Trained in Risk_V2)
#San Diego: Everything was predicted as Low


#TO DO!! 
#TO DO: CLASSIFER MODEL TRAINED ON FIRST 7 WEEKS 



