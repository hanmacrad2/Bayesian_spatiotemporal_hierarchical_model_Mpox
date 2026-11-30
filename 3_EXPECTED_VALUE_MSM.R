
#MSM POPULATION  
#ORDERED BY MSM POPULATION SIZE (USING GREY REFERENCE)
df_msm_pop <- data.frame(
  Jurisdiction = c("California", "Texas", "NewYork", "Florida", "Illinois",
                   "Pennsylvania", "Ohio", "NewJersey", 
                   "Georgia", "Michigan", "Virginia", "Washington",
                   "Massachusetts", "Arizona", "NorthCarolina", 
                   "Maryland", "Minnesota", "Tennessee", "Colorado",
                   "Missouri", 
                   "Indiana", "Oregon", "Wisconsin", "Nevada",
                   "Kentucky", "Connecticut", "Louisiana",
                   "Alabama", "Oklahoma", "DistrictofColumbia", 
                   "SouthCarolina", "Utah", "RhodeIsland", "Kansas", "Iowa", "Arkansas", "Mississippi", 
                   "NewMexico", "Hawaii", "Maine", "NewHampshire", "Nebraska", "WestVirginia", 
                   "Delaware", "Idaho", "Vermont", "Montana", "SouthDakota", "Alaska", "NorthDakota", 
                   "Wyoming", "PuertoRico", "NewYorkCity", "Philadelphia", "LA", "SanDiego"),
  
  MSM_Population = c(792750, 371781, 371087, 340163, 199486,
                     162745, 144367, 132520, 131374, 113860, 112785,
                     111960, 111625, 110344, 103010,
                     84465, 83027, 73639, 73357, 70783, # Missouri
                     70103, 61607, 59078, 51726, # Nevada
                     47034, 43313, 41492, 40600, 37739, # Oklahoma
                     36775, # DC
                     36316, 33294, 23815, 22900, 20753, 19264, 18992, 17969, 15411, 15071, 
                     14122, 13199, 13063, 13049, 9907, 7069, 6374, 5171, 5074, 4447, 3225,
                     53369,  222663, 29595, 251521, 80968) 
)

#STATE_CODES


#DF STATE MSM POPULATION + STATE_ID MAPPING
df_state_pop_msm = merge(state_mapping, df_msm_pop, by = 'Jurisdiction')

#ORDER BY STATE_ID 
df_state_pop_msm <- df_state_pop_msm %>%
  dplyr::arrange(State_ID) 

#SAVE RDS STEP 3
data_file_name3 = 'df_state_pop_msm.rds'
saveRDS(df_state_pop_msm, paste0(DATA_FINAL_FOLDER, data_file_name3))


#******************************************************
#CALCULATE EXPECTED VALUE OF CASES IN MSM STATE POPULATION
total_us_msm = sum(df_state_pop_msm$MSM_Population) #5,104,077
total_us_msm

#MERGE I: Expected Value: Merge Mpox data + MSM population + weekly rate
data_mpox_with_msm <- data_mpox %>%
  left_join(df_state_pop_msm %>% select(-Jurisdiction), by = "State_ID")

#data_mpox_with_msm <- merge(data_mpox, df_state_pop_msm, by = 'State_ID')

#2. Step 2: Weekly Mpox Rate
df_weeky_total_cases <- aggregate(Cases ~ Week_Year, data = data_mpox, sum)

#Rename column
colnames(df_weeky_total_cases)[colnames(df_weeky_total_cases) == "Cases"] <- "total_us_weekly_cases"

#Compute weekly rate
df_weeky_total_cases$us_weekly_rate = df_weeky_total_cases$total_us_weekly_cases/total_us_msm 

#MERGE II: 
data_mpox_with_msm <- merge(data_mpox_with_msm, df_weeky_total_cases, by = "Week_Year")

#3, Calculate the expected rate (Ei) for each state in each week_year
data_mpox_with_msm$Ei <- data_mpox_with_msm$us_weekly_rate*data_mpox_with_msm$MSM_Population

#Order
# data_mpox_with_msm <- data_mpox_with_msm %>%
#   dplyr::arrange(Year) 
# 
# # Convert Week_Year to a numeric variable
# data_mpox_with_msm <- data_mpox_with_msm %>%
#   mutate(Week_Number = as.numeric(factor(Week_Year, levels = unique(Week_Year))))





# Now, data_mpox_with_msm contains the expected rates (Ei)
head(data_mpox_with_msm)

#CHECK EI = 1
data_mpox_with_msm %>% filter(Week_Year == "23_2022") %>% pull(Ei) %>% sum()
data_mpox_with_msm %>% filter(Week_Year == "24_2022") %>% pull(Ei) %>% sum()
data_mpox_with_msm %>% filter(Week_Year == "9_2024") %>% pull(Ei) %>% sum()

# data_mpox_with_msm %>% filter(Week == 23 & Year == 2022) %>% pull(Ei) %>% sum()
# data_mpox_with_msm %>% filter(Week == 24 & Year == 2022) %>% pull(Ei) %>% sum()
# data_mpox_with_msm %>% filter(Week == 9 & Year == 2024) %>% pull(Ei) %>% sum()


#SAVE FINAL
file_name_msm = 'data_mpox_with_msm.rds'
saveRDS(data_mpox_with_msm, paste0(DATA_FINAL_FOLDER, file_name_msm))




#LOAD
data_mpox_with_msm = readRDS(paste0(DATA_FINAL_FOLDER, file_name_msm))
#data_mpox_with_msm_orig = data_mpox_with_msm


#FINISHED
#***********************************************************
#ARRANGE IN ALPHABETICAL
df_state_pop_msm <- df_state_pop_msm %>%
  dplyr::arrange(Jurisdiction)  # Sort in ascending alphabetical order

df_state_pop_msm$State_ID = seq_along(df_state_pop_msm$Jurisdiction)


#EXTRA
#list_extra_states = c("PuertoRico", "NewYorkCity", "Philadelphia", "LA", "SanDiego")
#list_extra_msm_pop = c(53369, 185544, 29595, 523000, 103040)
 
