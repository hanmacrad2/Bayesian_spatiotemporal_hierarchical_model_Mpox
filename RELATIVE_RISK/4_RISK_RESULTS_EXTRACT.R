#4. RESULTS - EXTRACT THE RISK

# Get unique State_IDs and Week_Years
state_ids <- unique(data_mpox_with_msm$State_ID)
week_years <- unique(data_mpox_with_msm$Week_Year)
risk_df <- expand.grid(State_ID = state_ids, Week_Year = week_years)


#1. Spatial effect (per jurisdiction)
spatial_effects <- inla_res$summary.random$State_ID[, c("ID", "mean")]
colnames(spatial_effects) <- c("State_ID", "spatial_effect")

#2. Temporal effect (per time point)
temporal_effects <- inla_res$summary.random$Week_Year[, c("ID", "mean")]
colnames(temporal_effects) <- c("Week_Year", "temporal_effect")

#MERGE I spatial effects into risk_df
risk_df <- merge(risk_df, spatial_effects, by = "State_ID", all.x = TRUE)

#MERGE II temporal effects into risk_df
risk_df <- merge(risk_df, temporal_effects, by = "Week_Year", all.x = TRUE)

#2. COMPUTE RELATIVE RISK
risk_df$log_relative_risk <- risk_df$spatial_effect + risk_df$temporal_effect

# Convert to relative risk
risk_df$relative_risk <- exp(risk_df$log_relative_risk)

# View first few rows
head(risk_df)


#MERGE
risk_df = merge(risk_df, us_states, by = 'NAME')

#US STATES
us_state_names <- us_risk_results %>%
  dplyr::select(State_ID, NAME)

#Merge
risk_df = merge(risk_df, us_state_names, by = 'State_ID')

#CALI RESULTS
risk_cali = filter(risk_df, NAME == 'California')

#*********************
#* PLOTS

risk_df$State_ID <- as.factor(risk_df$State_ID)

library(ggridges)

ggplot(risk_df, aes(x = Week_Year, y = as.factor(State_ID), height = relative_risk, fill = ..x..)) +
  geom_density_ridges_gradient(scale = 2) +
  scale_fill_viridis_c() +
  theme_minimal() +
  labs(title = "Relative Risk Distribution Over Time",
       x = "Week-Year", 
       y = "Jurisdiction")

ggplot(risk_df, aes(x = as.factor(Week_Year), y = relative_risk)) +
  geom_boxplot() +
  theme_minimal() +
  labs(title = "Distribution of Relative Risk Over Time",
       x = "Week-Year", 
       y = "Relative Risk") +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))

