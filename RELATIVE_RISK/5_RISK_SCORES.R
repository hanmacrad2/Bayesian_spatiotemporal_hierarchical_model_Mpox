#EXTRACT RISK SCORES

# RESULTS
library(dplyr)

# 1. Extract Fixed Effect (Intercept)
alpha3 <- inla_res3$summary.fixed["(Intercept)", "mean"]

# 2. Extract Spatial Effects (BYM Model)
spatial_effects3 <- inla_res3$summary.random$State_ID

# 3. Extract Temporal Effects (RW1)
temporal_rw1_effects3 <- inla_res3$summary.random$Week_Number

# 4. Extract Unstructured Temporal Effects (IID)
temporal_iid_effects3 <- inla_res3$summary.random$Week_Number1

# 5. Extract Interaction Effects (State_ID_Week_Number)
interaction_effects3 <- inla_res3$summary.random$State_ID_Week_Number

# 6. Create a Data Frame for Results
df_relative_risk3 <- data_mpox_with_msm_orig %>%
  mutate(interaction_id = as.character(State_ID_Week_Number)) %>%
  left_join(spatial_effects3 %>% mutate(State_ID = as.numeric(ID), spatial_effect = mean) %>% select(State_ID, spatial_effect), by = c("State_ID")) %>%
  left_join(temporal_rw1_effects3 %>% mutate(Week_Number = as.numeric(ID), temporal_rw1_effect = mean) %>% select(Week_Number, temporal_rw1_effect), by = c("Week_Number")) %>%
  left_join(temporal_iid_effects3 %>% mutate(Week_Number1 = as.numeric(ID), temporal_iid_effect = mean) %>% select(Week_Number1, temporal_iid_effect), by = c("Week_Number1")) %>%
  left_join(interaction_effects3 %>% mutate(interaction_id = as.character(ID), interaction_effect = mean) %>% select(interaction_id, interaction_effect), by = c("interaction_id")) %>%
  select(State_ID, Week_Number, spatial_effect, temporal_rw1_effect, temporal_iid_effect, interaction_effect)


# 7. Compute Log-Relative Risk
df_relative_risk3$log_rr <- alpha3 + df_relative_risk3$spatial_effect +
  df_relative_risk3$temporal_rw1_effect + df_relative_risk3$temporal_iid_effect +
  df_relative_risk3$interaction_effect

# 8. Compute Relative Risk
df_relative_risk3$relative_risk <- exp(df_relative_risk3$log_rr)

# View the Results
head(df_relative_risk3)

#CHECK 
df_rr_total33 <- df_relative_risk3 %>%
  mutate(State_ID = as.numeric(as.character(State_ID))) %>%  # Convert factor to numeric
  left_join(data_mpox_with_msm_orig, by = c("State_ID", "Week_Number"))

#**************
#CHECKS!
df_rr_total33 <- df_rr_total33 %>% mutate(est_mu = relative_risk*Ei)

plot(df_rr_total33$Cases, df_rr_total33$est_mu, 
     xlab = 'Cases', ylab = 'Mean of Poisson = R.Risk*Expecation',
     main = 'Observed Cases vs. Estimated Poisson Mean (Relative Risk * Expected Cases)')


plot(df_rr_total33$Cases, df_rr_total33$est_mu, 
     xlab = 'Cases', 
     ylab = 'Mean of Poisson = R.Risk * Expectation',
     main = 'Observed Cases vs. Estimated Poisson Mean (Relative Risk * Expected Cases)',
     cex.lab = 1.2,   # Increase axis label size
     cex.main = 1.3,  # Increase title size
     cex.axis = 1.2   # Increase axis tick label size
)


#EXTRA
colnames(df_rr_total33)[colnames(df_rr_total33) == "Jurisdiction.y"] <- "Jurisdiction"

file_rr3 = 'rr_risk3_results_Monday_24_03_25.rds'
saveRDS(df_rr_total33, paste0(DATA_FINAL_FOLDER, file_rr3))

#AMAZING PASSED THE POISSON MODEL TESTS; CASES ~ MEAN OF POISSON: RISK*EXPECTATION


#Average rr risk by week number
relative_risk_per_week <- df_rr_total33 %>%
  group_by(Week_Number) %>%
  summarise(avg_relative_risk = mean(relative_risk, na.rm = TRUE))

print(relative_risk_per_week$avg_relative_risk)














