#DATA SETUP
data_mpox_with_msm_risk2 <- data_mpox_with_msm_risk # Create a copy

# Calculate quantiles of Cases
quantiles_cases <- quantile(data_mpox_with_msm_risk2$Cases, probs = c(0, 0.2, 0.4, 0.6, 0.8, 1))

# Define categories based on Cases quantiles
data_mpox_with_msm_risk2 <- data_mpox_with_msm_risk2 %>%
  mutate(Risk_Category_Quantile = case_when(
    Cases <= quantiles_cases[2] ~ "Very_Low",
    Cases <= quantiles_cases[3] ~ "Low",
    Cases <= quantiles_cases[4] ~ "Medium",
    Cases <= quantiles_cases[5] ~ "Med_High",
    Cases <= quantiles_cases[6] ~ "High",
    TRUE ~ "Very_High"
  ))

# View the results
head(data_mpox_with_msm_risk2)
table(data_mpox_with_msm_risk2$Risk_Category_Quantile) # See distribution

#OPTION 2
# Define categories
data_mpox_with_msm_risk2 <- data_mpox_with_msm_risk2 %>%
  mutate(Risk_Category_Threshold = case_when(
    Cases == 0 ~ "Very_Low", # Explicitly handle zero cases
    Cases <= quantiles_non_zero[2] ~ "Low",
    Cases <= quantiles_non_zero[3] ~ "Medium",
    Cases <= quantiles_non_zero[4] ~ "Med_High",
    Cases <= quantiles_non_zero[5] ~ "High",
    TRUE ~ "Very_High"
  ))



# Load dplyr
library(dplyr)

#DATA SETUP
data_mpox_with_msm_risk2 <- data_mpox_with_msm_risk # Create a copy

# Set a minimum threshold
min_threshold <- 1 # Adjust as needed

# Separate zero and non-zero cases
non_zero_cases <- data_mpox_with_msm_risk2$Cases[data_mpox_with_msm_risk2$Cases > min_threshold]

# Calculate quantiles for non-zero cases
quantiles_non_zero <- quantile(non_zero_cases, probs = c(0, 0.25, 0.5, 0.75, 1))

# Define categories
data_mpox_with_msm_risk2 <- data_mpox_with_msm_risk2 %>%
  mutate(Risk_Category_Threshold = case_when(
    Cases == 0 ~ "Very_Low",
    Cases <= quantiles_non_zero[2] ~ "Low",
    Cases <= quantiles_non_zero[3] ~ "Medium",
    Cases <= quantiles_non_zero[4] ~ "Med_High",
    Cases <= quantiles_non_zero[5] ~ "High",
    TRUE ~ "Very_High"
  ))

# View the results
head(data_mpox_with_msm_risk2)
table(data_mpox_with_msm_risk2$Risk_Category_Threshold) # See distribution
