#CORRELATIONS OF LAGGED DAT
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


#CASES SAN DIEGO
cases_sd <- data_mpox_with_msm %>%
  filter(Jurisdiction == "SanDiego") %>%
  select(Week_Year, Week_Number, Cases)  # Also include Week_Year

df_relative_risk2 <- df_relative_risk %>%
  left_join(cases_sd, by = c("Week_Year", "Week_Number"), suffix = c("", "_SanDiego"))


#REMOVE 2023;
df_relative_risk_23_24 =  df_relative_risk2 %>% filter(Year >= 2023)

#**********************************************************************
#FUNCTIONS FOR PLOTTING
#*********************************************************************

# Create a function



#2022 - 2022
#APPL FUNCTIONS 
# For lag 1
plot_san_diego_correlation(df_relative_risk2, lag_weeks = 1)

# For lag 2
plot_san_diego_correlation(df_relative_risk2, lag_weeks = 2)

# For lag 3
plot_san_diego_correlation(df_relative_risk2, lag_weeks = 3)

# For lag 4
plot_san_diego_correlation(df_relative_risk2, lag_weeks = 4)

# For lag 5
plot_san_diego_correlation(df_relative_risk2, lag_weeks = 5)

plot_san_diego_correlation(df_relative_risk2, lag_weeks = 6)

plot_san_diego_correlation(df_relative_risk2, lag_weeks = 8)

#**********
#APPL FUNCTIONS 
#2023
plot_san_diego_correlation(df_relative_risk_23_24, lag_weeks = 1)

# For lag 2
plot_san_diego_correlation(df_relative_risk_23_24, lag_weeks = 2)

# For lag 3
plot_san_diego_correlation(df_relative_risk_23_24, lag_weeks = 3)

# For lag 4
plot_san_diego_correlation(df_relative_risk_23_24, lag_weeks = 4)

