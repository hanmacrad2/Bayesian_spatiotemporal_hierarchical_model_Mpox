#CASE CORRELATIONS; 2024 ONLY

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


#REMOVE 2023;

df_relative_risk_23_24 =  df_relative_risk2 %>% filter(Year >= 2023)


#CASE COUNT CORRELATIONS
correlations_cases_23 <- df_relative_risk_23_24 %>%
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

top_24_cases_23 <- correlations_cases_23 %>%
  filter(Jurisdiction %in% top_24_jurisdictions)


ggplot(
  df_relative_risk_23_24 %>% 
    filter(Jurisdiction %in% top_24_jurisdictions, Jurisdiction != "SanDiego"),
  aes(x = prev_week_cases, y = Cases_SanDiego, color = Jurisdiction)
) +
  geom_point(size = 1.5) +  # Limit the number of columns to 6 to show 24 plots in total
  geom_text(
    data = top_24_cases_23,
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






#**********************************************
#*
#* PLOT TOP 24
#* 
#************************************************

#*******************************
# 2B: Select only top 24 jurisdictions
top_24_jurisdictions <- jurisdiction_order[1:24]

jurisdiction_order <- data_mpox_with_msm %>%
  group_by(Jurisdiction) %>%
  summarise(Total_Cases = sum(Cases, na.rm = TRUE)) %>%
  arrange(desc(Total_Cases)) %>%
  pull(Jurisdiction) %>%
  as.character()

top_24_jurisdictions <- jurisdiction_order[1:24]
df_mpox_24 <- data_mpox_with_msm %>% 
  filter(Jurisdiction %in% top_24_jurisdictions)

