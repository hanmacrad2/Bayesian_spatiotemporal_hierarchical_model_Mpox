#RISK RESULTS

head(data_preds_us_2)

#SAN DIEGO
data_preds_2_sd = data_preds_us_2 %>%filter(Jurisdiction == 'SanDiego')


#ACCURACY (70%)
data_preds_22_week_35
data_preds_sd_2022 = data_preds_22_week_35 %>% filter(Jurisdiction == 'SanDiego')

results_sd_2022_pres = cbind(data_preds_sd_2022$Risk_Category, data_preds_sd_2022$Predicted_Risk_Category)

results_sd_2022_pres <- data.frame(
  Actual = data_preds_sd_2022$Risk_Category,
  Predicted = data_preds_sd_2022$Predicted_Risk_Category
)


