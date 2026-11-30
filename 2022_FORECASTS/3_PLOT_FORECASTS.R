#PLOT FORECASTS

#************
#PLOT

# Label training and test data
train_data_sd = train_data %>% filter(Jurisdiction == 'SanDiego')
preds_sd = df_predictions_22 %>% filter(Jurisdiction == 'SanDiego')

train_sd_cases <- train_data_sd %>% mutate(Type = "Training")
forecast_sd_cases <- data_preds_us_2022_7_sd %>% mutate(Type = "Test")

# Combine into one plot_data frame
plot_data <- bind_rows(train_sd_cases, forecast_sd_cases)

# Plot
forecast_sd_cases$Type <- "Forecast"

ggplot(plot_data, aes(x = Week_Number, y = Cases, color = Type)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  geom_line(data = forecast_sd_cases, aes(x = Week_Number, y = Predicted_Cases,  color = Type), 
            size = 1, linetype = "dashed") +
  scale_color_manual(values = c("Training" = "blue", "Test" = "black","Forecast" = "red")) +
  labs(
    title = "Forecasts for Mpox in San Diego County 2022 using a Bayesian Hierarchical Spatiotemporal model trained on 7 weeks of Mpox Cases across 56 U.S Jurisdictions",
    x = "Week Number (2022)",
    y = "Cases"
  ) + scale_x_continuous(
    breaks = c(1, 6, 11, 16, 21, 26, 31),     # Choose Week_Numbers that match months (you can adjust)
    labels = c("June", "July", "Aug", "Sept", "Oct", "Nov", "Dec")
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 15, face = "bold"),     # Title size
    axis.title = element_text(size = 14),                    # Axis title size
    axis.text = element_text(size = 12),                     # Axis numbers size
    strip.text = element_text(size = 12, face = "bold"),     # Facet labels
    legend.text = element_text(size = 12),    # Legend labels size
    legend.title = element_text(size = 13)    # Legend title size (if you have one)
  ) +
  geom_vline(xintercept = 7.5, linetype = "dashed", color = "black") +  # forecast starts
  annotate("text", x = 8, y = max(plot_data$Cases, na.rm = TRUE), label = "Forecast Starts", 
           hjust = 0, vjust = -1)


#APPLY