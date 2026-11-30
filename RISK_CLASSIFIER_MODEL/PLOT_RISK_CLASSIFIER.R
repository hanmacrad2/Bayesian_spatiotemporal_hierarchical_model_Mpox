#PLOT
# Prepare data
df_plot <- df_predictions_class_risk %>%
  filter(Jurisdiction == "SanDiego") %>%
  mutate(
    Risk_Level_Num = as.integer(factor(Risk_Category, levels = c("Level_0", "Level_1", "Level_2", "Level_3"))) - 1,
    Pred_Risk_Level_Num = as.integer(factor(Pred_Risk_Category, levels = c("Level_0", "Level_1", "Level_2", "Level_3"))) - 1
  )

# Multiply cases so they match scale of risk for dual axis
df_plot <- df_plot %>%
  mutate(
    Cases_Scaled = Cases * 0.03  # adjust factor depending on typical case range
  )

# Plot
ggplot(df_plot, aes(x = Week_Number)) +
  # TRUE RISK (RED dashed, triangle)
  geom_line(aes(y = Risk_Level_Num, color = "True Risk", linetype = "True Risk"), size = 1) +
  geom_point(aes(y = Risk_Level_Num, color = "True Risk", shape = "True Risk"), size = 4) +
  
  # PREDICTED RISK (BLUE solid, circle)
  geom_line(aes(y = Pred_Risk_Level_Num, color = "Predicted Risk", linetype = "Predicted Risk"), size = 1) +
  geom_point(aes(y = Pred_Risk_Level_Num, color = "Predicted Risk", shape = "Predicted Risk"), size = 3) +
  
  # CASES (BLACK on secondary axis)
  geom_line(aes(y = Cases_Scaled, color = "Cases"), size = 1) +
  geom_point(aes(y = Cases_Scaled, color = "Cases", shape = "Cases"), size = 3, stroke = 1.5) + # Increased stroke for thicker outline
  
  # Y-axes
  scale_y_continuous(
    name = "Risk Level",
    breaks = 0:3,
    labels = paste0("Level_", 0:3),
    sec.axis = sec_axis(~ . / 0.03, name = "Cases")  # rescale for secondary axis
  ) +
  
  # Colors, Linetypes, and Shapes
  scale_color_manual(name = NULL, values = c("True Risk" = "red", "Predicted Risk" = "blue", "Cases" = "black")) +
  scale_linetype_manual(name = NULL, values = c("True Risk" = "dashed", "Predicted Risk" = "solid", "Cases" = "solid")) +
  scale_shape_manual(name = NULL, values = c("True Risk" = 17, "Predicted Risk" = 16, "Cases" = 16)) + # Cases are filled circle
  
  # Legend grouping with override.aes - CORRECTED SHAPES FOR LEGEND
  guides(
    color = guide_legend(override.aes = list(linetype = c("dashed", "solid", "solid"),
                                             shape = c(16, 16, 17))), # Circle, Circle, Filled Circle
    linetype = FALSE,
    shape = FALSE
  ) +
  
  labs(
    title = "Predicted & True Risk vs. Cases (San Diego)",
    x = "Week Number"
  ) +
  theme_minimal() +
  theme(
    axis.title.y.left = element_text(color = "blue"),
    axis.title.y.right = element_text(color = "black"),
    axis.text.y.left = element_text(color = "blue"),
    axis.text.y.right = element_text(color = "black"),
    legend.position = "top",
    legend.title = element_blank()
  )