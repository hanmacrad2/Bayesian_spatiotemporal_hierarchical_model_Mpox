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

 
#MODEL SETUP
hyper_params_priors <- list(prec = list(param = c(0.001, 0.001)))

#Model
formula <- Cases~ 1 + 
  f(Week_Number, model = "rw1",  constr = TRUE, hyper = list(prec = list(param = c(0.001, 0.001)))) + 
  f(State_ID, model = "besag", graph = adj_matrix, hyper = hyper_params_priors)

#RUN MODEL
inla_res <- inla(
  formula, 
  family = "poisson",
  data = data_mpox_with_msm, 
  E = Ei,  # Ensure this makes sense for your expected cases
  control.predictor = list(compute = TRUE), 
  control.compute = list(return.marginals.predictor = TRUE)  # Correct argument
)

#DATA
data_mpox_with_msm_results = data_mpox_with_msm

#MODEL RESULT FROM INLA (TO EXTRACT RELATIVE RISK)
linear_predictor <- inla_res$summary.linear.predictor %>%
  as.data.frame() %>%
  select(mean) %>%
  rename(log_relative_risk = mean)

#ADD ROWS
data_mpox_with_msm_results$row_num <- 1:nrow(data_mpox_with_msm_results)
linear_predictor$row_num <- 1:nrow(data_mpox_with_msm_results)

#JOIN WITH DATA MPOX
df_relative_risk <- data_mpox_with_msm_results %>%
left_join(linear_predictor, by = "row_num") %>%
mutate(
  relative_risk = exp(log_relative_risk)
)

#PREV WEEK
# Add prev_week_cases by shifting the 'Cases' column within each Jurisdiction and replace NA with 0
df_relative_risk <- df_relative_risk %>%
  group_by(Jurisdiction) %>%
  mutate(prev_week_cases = lag(Cases, order_by = Week_Number)) %>%
  replace_na(list(prev_week_cases = 0)) %>%
  ungroup()

# Check the first few rows to see the result
head(df_relative_risk)


#PLOT correlation by jurisdicition


#****************************************************************************
# 
# 1. RELATIVE RISK IN SAN DIEGO (CORRELATION WITH PREVIOUS CASE )
#
#*************************************************************************


#****************************************************************************
# PLOT BY JURISDICTION
#*************************************************************************

# Step 1: Extract San Diego relative risk with Week_Year and Week_Number
rel_risk_sd <- df_relative_risk %>%
  filter(Jurisdiction == "SanDiego") %>%
  select(Week_Year, Week_Number, relative_risk)  # Also include Week_Year

# Step 2: Join relative risk for San Diego to the main dataset
df_relative_risk <- df_relative_risk %>%
  left_join(rel_risk_sd, by = c("Week_Year", "Week_Number"), suffix = c("", "_SanDiego"))

#*******************************
#2A: ORDER THE RELATIVE RISK BY MAXIMUM CORRELATION
correlations <- df_relative_risk %>%
  filter(Jurisdiction != "SanDiego") %>%
  filter(!is.na(prev_week_cases) & !is.na(relative_risk_SanDiego)) %>%
  group_by(Jurisdiction) %>%
  summarise(
    correlation = ifelse(
      sd(prev_week_cases) > 0 & sd(relative_risk_SanDiego) > 0,
      cor(prev_week_cases, relative_risk_SanDiego, use = "complete.obs"),
      NA_real_
    ),
    .groups = "drop"
  ) %>%
  filter(!is.na(correlation)) %>%
  arrange(desc(correlation))


#PLOT
# Reorder Jurisdiction based on correlations
df_relative_risk$Jurisdiction <- factor(df_relative_risk$Jurisdiction, 
                                      levels = correlations$Jurisdiction)

#*******************************
#2B:  ORDER THE RELATIVE RISK BY CASE COUNT!!
jurisdiction_order <- df_relative_risk %>%
  group_by(Jurisdiction) %>%
  summarise(Total_Cases = sum(Cases, na.rm = TRUE)) %>%
  arrange(desc(Total_Cases)) %>%
  pull(Jurisdiction)

# Reorder Jurisdiction in df_nn_forecast based on total cases
df_relative_risk$Jurisdiction <- factor(df_relative_risk$Jurisdiction, levels = jurisdiction_order)


#*******************************
#2B:  PLOT
# Step 4: Create the plot
ggplot(df_relative_risk %>% filter(Jurisdiction != "SanDiego"), aes(x = prev_week_cases)) +
  geom_point(aes(y = relative_risk_SanDiego, color = Jurisdiction), size = 1.5) +  # Scatter plot for correlation
  facet_wrap(~ Jurisdiction, scales = "free_y") +  # Facet by jurisdiction
  theme_minimal() +
  scale_color_manual(values = rainbow(length(unique(correlations$Jurisdiction)))) +  # Random colors for each jurisdiction
  labs(title = "San Diego Relative Risk Correlation - Correlation between previous week case count across all jurisdictions at time T-1 and the Relative Risk for San Diego at time T",
       x = "Previous Week Cases",
       y = "Relative Risk (San Diego)") +
  theme(strip.text.x = element_text(size = 8, face = "bold"),
        axis.text.x = element_text(size = 6),
        axis.text.y = element_text(size = 6),
        legend.position = "none")


#*******************************
# PLOT WITH LABELLED CORRELATION ON PLOT
# First filter correlations to just the top 24 jurisdictions (excluding SanDiego)

correlations$Jurisdiction <- factor(correlations$Jurisdiction, levels = jurisdiction_order)

ggplot(
  df_relative_risk %>% 
    filter(Jurisdiction != "SanDiego"),
  aes(x = prev_week_cases, y = relative_risk_SanDiego, color = Jurisdiction)
) +
  geom_point(size = 1.5) +
  facet_wrap(~ Jurisdiction, scales = "free_y") +
  geom_text(
    data = correlations,
    aes(
      x = Inf, y = Inf,
      label = paste0("r = ", round(correlation, 2))
    ),
    inherit.aes = FALSE,
    hjust = 1.1, vjust = 1.1,
    size = 4,
    color = "black"
  ) +
  theme_minimal() +
  scale_color_manual(values = rainbow(length(unique(jurisdiction_order)))) +
  labs(
    title = "San Diego Relative Risk Correlation: \nCorrelation between previous week case count across jurisdictions and San Diego relative risk at T",
    x = "Previous Week Cases",
    y = "Relative Risk (San Diego)"
  ) +
  theme(
    strip.text.x = element_text(size = 8, face = "bold"),
    axis.text.x = element_text(size = 6),
    axis.text.y = element_text(size = 6),
    legend.position = "none"
  )



#**********************************************
#*
#* PLOT TOP 24
#* 
#************************************************

#*******************************
# 2B: Select only top 24 jurisdictions
top_24_jurisdictions <- jurisdiction_order[1:24]

top_24_correlations <- correlations %>%
  filter(Jurisdiction %in% top_24_jurisdictions)

#*******************************
# PLOT TOP 24
ggplot(
  df_relative_risk %>% 
    filter(Jurisdiction %in% top_24_jurisdictions, Jurisdiction != "SanDiego"),
  aes(x = prev_week_cases)
) +
  geom_point(aes(y = relative_risk_SanDiego, color = Jurisdiction), size = 1.5) +
  facet_wrap(~ Jurisdiction, scales = "free_y") +
  theme_minimal() +
  scale_color_manual(values = rainbow(length(unique(top_24_jurisdictions)))) +
  labs(
    title = "San Diego Relative Risk Correlation (Top 24 Jurisdictions): \nCorrelation between previous week case count across all jurisdictions at time T-1 and the Relative Risk for San Diego at time T" ,
    x = "Previous Week Cases",
    y = "Relative Risk (San Diego)"
  ) +
  theme(
    strip.text.x = element_text(size = 8, face = "bold"),
    axis.text.x = element_text(size = 6),
    axis.text.y = element_text(size = 6),
    legend.position = "none"
  )



#*******************************
# PLOT TOP 24 WITH CORRELATION ON PLOT
# First filter correlations to just the top 24 jurisdictions (excluding SanDiego)
top_24_correlations <- correlations %>%
  filter(Jurisdiction %in% top_24_jurisdictions)

ggplot(
  df_relative_risk %>% 
    filter(Jurisdiction %in% top_24_jurisdictions, Jurisdiction != "SanDiego"),
  aes(x = prev_week_cases, y = relative_risk_SanDiego, color = Jurisdiction)
) +
  geom_point(size = 1.5) +
  facet_wrap(~ Jurisdiction, scales = "free_y", ncol = 6) +  # Limit the number of columns to 6 to show 24 plots in total
  geom_text(
    data = top_24_correlations,
    aes(
      x = Inf, y = Inf,
      label = paste0("r = ", round(correlation, 2))
    ),
    inherit.aes = FALSE,
    hjust = 1.1, vjust = 1.1,
    size = 4,
    color = "black"
  ) +
  theme_minimal() +
  scale_color_manual(values = rainbow(length(unique(top_24_jurisdictions)))) +
  labs(
    title = "San Diego Relative Risk Correlation (Top 24 Jurisdictions): \nCorrelation between previous week case count across jurisdictions and San Diego relative risk at T",
    x = "Previous Week Cases",
    y = "Relative Risk (San Diego)"
  ) +
  theme(
    strip.text.x = element_text(size = 8, face = "bold"),
    axis.text.x = element_text(size = 6),
    axis.text.y = element_text(size = 6),
    legend.position = "none"
  )



#****************************************************************************
# 
# 2. CASES IN SAN DIEGO (CORRELATION WITH PREVIOUS CASE )
#
#*************************************************************************

#CASES SAN DIEGO
cases_sd <- data_mpox_with_msm %>%
  filter(Jurisdiction == "SanDiego") %>%
  select(Week_Year, Week_Number, Cases)  # Also include Week_Year

df_relative_risk2 <- df_relative_risk %>%
  left_join(cases_sd, by = c("Week_Year", "Week_Number"), suffix = c("", "_SanDiego"))


#CASE COUNT CORRELATIONS
correlations_cases <- df_relative_risk2 %>%
  filter(Jurisdiction != "SanDiego") %>%
  filter(!is.na(prev_week_cases) & !is.na(Cases_SanDiego)) %>%
  group_by(Jurisdiction) %>%
  summarise(
    correlation = ifelse(
      sd(prev_week_cases) > 0 & sd(Cases_SanDiego) > 0,
      cor(prev_week_cases, Cases_SanDiego, use = "complete.obs"),
      NA_real_
    ),
    .groups = "drop"
  ) %>%
  filter(!is.na(correlation)) %>%
  arrange(desc(correlation))

top_24_cases <- correlations_cases %>%
  filter(Jurisdiction %in% top_24_jurisdictions)


ggplot(
  df_relative_risk2 %>% 
    filter(Jurisdiction %in% top_24_jurisdictions, Jurisdiction != "SanDiego"),
  aes(x = prev_week_cases, y = Cases_SanDiego, color = Jurisdiction)
) +
  geom_point(size = 1.5) +  # Limit the number of columns to 6 to show 24 plots in total
  geom_text(
    data = top_24_cases,
    aes(
      x = Inf, y = Inf,
      label = paste0("r = ", round(correlation, 2))
    ),
    inherit.aes = FALSE,
    hjust = 1.1, vjust = 1.1,
    size = 4,
    color = "black"
  ) +
  facet_wrap(~ Jurisdiction, scales = "free_y", ncol = 6) +  # Limit the number of columns to 6 to show 24 plots in total
  theme_minimal() +
  scale_color_manual(values = rainbow(length(unique(top_24_jurisdictions)))) +
  labs(
    title = "San Diego case count Correlation (Top 24 Jurisdictions): \nCorrelation between previous week case count across jurisdictions and San Diego relative case count at time T",
    x = "Previous Week Cases",
    y = "Case Count (San Diego)"
  ) +
  theme(
    strip.text.x = element_text(size = 8, face = "bold"),
    axis.text.x = element_text(size = 6),
    axis.text.y = element_text(size = 6),
    legend.position = "none"
  )
