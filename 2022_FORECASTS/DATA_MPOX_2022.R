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

#2022 DATA
data_mpox_2022 = data_mpox_with_msm %>% filter(Year == 2022)

#PLOT
ggplot(data_mpox_2022, aes(x = Week_Number, y = Cases, color = Jurisdiction, group = Jurisdiction)) +
  geom_line() +
  labs(title = "Mpox Cases 2022: Weekly Cases by Jurisdiction",
       x = "Week Number",
       y = "Cases",
       color = "Jurisdiction") +
  theme_minimal()

#PLOT 
jurisdiction_order <- data_mpox_2022 %>%
  group_by(Jurisdiction) %>%
  summarise(Total_Cases = sum(Cases, na.rm = TRUE)) %>%
  arrange(desc(Total_Cases)) %>%
  pull(Jurisdiction)

# Reorder Jurisdiction in df_nn_forecast based on total cases
data_mpox_2022$Jurisdiction <- factor(data_mpox_2022$Jurisdiction, levels = jurisdiction_order)

# Create facet plot with reordered jurisdictions
ggplot(data_mpox_2022, aes(x = Week_Number)) +
  # Actual cases (black line)
  geom_line(aes(y = Cases, color = Jurisdiction), size = 0.8) +
  # Predicted cases (blue dashed line)
  #geom_line(aes(y = Predicted_Cases, color = "Predicted Cases"), size = 0.8, linetype = "dashed") +
  # Facet by reordered Jurisdiction
  facet_wrap(~ Jurisdiction, scales = "free_y") +
  # Theme and labels
  theme_minimal() +
  #scale_color_manual(values = c("Actual Cases" = "black", "Predicted Cases" = "blue")) +
  labs(title = "Mpox data 2022",
       x = "Week Number",
       y = "Number of Cases") +
theme(legend.position = "none")
 # + theme(strip.text.x = element_text(size = 8, face = "bold"),
 #       axis.text.x = element_text(size = 6),
 #      axis.text.y = element_text(size = 6),
 #       legend.position = "bottom")


#PLOT 2
ggplot(data_mpox_2022, aes(x = Week_Number)) +
  geom_line(aes(y = Cases, color = Jurisdiction), size = 0.8) +
  facet_wrap(~ Jurisdiction, scales = "free_y") +
  theme_minimal() +
  labs(title = "Mpox data 2022",
       x = "Week (2022)",
       y = "Number of Cases") +
  scale_x_continuous(
    breaks = c(2, 10, 18, 26),     # Choose Week_Numbers that match months (you can adjust)
    labels = c("June", "Aug", "Oct", "Dec")
  ) +
  theme(legend.position = "none") +
  theme(
    plot.title = element_text(size = 18, face = "bold"),     # Title size
    axis.title = element_text(size = 14),                    # Axis title size
    axis.text = element_text(size = 12),                     # Axis numbers size
    strip.text = element_text(size = 12, face = "bold"),     # Facet labels
    legend.position = "none"
  )

#***************************
#CALIFORNIA

data_cali_2022 = data_mpox_2022 %>% filter(Jurisdiction == 'California')
plot(seq_along(data_cali_2022$Cases), data_cali_2022$Cases, type = 'o') 

#***************************
#SAN DIEGO

data_sd_2022 = data_mpox_2022 %>% filter(Jurisdiction == 'SanDiego')
plot(seq_along(data_sd_2022$Cases), data_sd_2022$Cases, type = 'o') 
lines(seq_along(data_sd_2022$Cases), data_sd_2022$Cases, type = 'o', col = 'red') 
