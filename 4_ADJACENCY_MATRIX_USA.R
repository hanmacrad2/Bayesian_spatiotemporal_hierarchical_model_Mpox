library(dplyr)
library(readr)
library(tidyr)

# 1. Set folder path with CSVs
DATA_FOLDER <- "C:/Users/h2cra/OneDrive/Documents/UCSD/PROJECTS/Project_2_Mpox/Data/mobility/weekly_state_flows_2019/"
csv_files <- list.files(path = DATA_FOLDER, pattern = "*.csv", full.names = TRUE)

#FOLDER SAVE
DATA_FINAL_FOLDER <- "C:/Users/h2cra/OneDrive/Documents/UCSD/PROJECTS/Project_2_Mpox/Data/Data_final/"

#STATE CODES
state_jurisdictions <- c(
  "1" = "Alabama", "2" = "Alaska", "4" = "Arizona", "5" = "Arkansas", "6" = "California", 
  "8" = "Colorado", "9" = "Connecticut", "10" = "Delaware", "11" = "DistrictofColumbia", "12" = "Florida", 
  "13" = "Georgia", "15" = "Hawaii", "16" = "Idaho", "17" = "Illinois", "18" = "Indiana", 
  "19" = "Iowa", "20" = "Kansas", "21" = "Kentucky", "22" = "Louisiana", "23" = "Maine", 
  "24" = "Maryland", "25" = "Massachusetts", "26" = "Michigan", "27" = "Minnesota", "28" = "Mississippi", 
  "29" = "Missouri", "30" = "Montana", "31" = "Nebraska", "32" = "Nevada", "33" = "NewHampshire", 
  "34" = "NewJersey", "35" = "NewMexico", "36" = "NewYork", "37" = "NorthCarolina", "38" = "NorthDakota", 
  "39" = "Ohio", "40" = "Oklahoma", "41" = "Oregon", "42" = "Pennsylvania", "44" = "RhodeIsland", 
  "45" = "SouthCarolina", "46" = "SouthDakota", "47" = "Tennessee", "48" = "Texas", "49" = "Utah", 
  "50" = "Vermont", "51" = "Virginia", "53" = "Washington", "54" = "WestVirginia", "55" = "Wisconsin", 
  "56" = "Wyoming", "72" = "PuertoRico")

#"3653" = "NewYorkCity", "4254" = "Philadelphia", "6055" = "LA", "6056" = "SanDiego")

#Statecode_State_ID

# Define state codes without NA as the first entry
state_codes <- c(
  "1" = "AL", "2" = "AK", "4" = "AZ", "5" = "AR", "6" = "CA", 
  "8" = "CO", "9" = "CT", "10" = "DE", "11" = "DC", "12" = "FL", 
  "13" = "GA", "15" = "HI", "16" = "ID", "17" = "IL", "18" = "IN", 
  "19" = "IA", "20" = "KS", "21" = "KY", "22" = "LA", "23" = "ME", 
  "24" = "MD", "25" = "MA", "26" = "MI", "27" = "MN", "28" = "MS", 
  "29" = "MO", "30" = "MT", "31" = "NE", "32" = "NV", "33" = "NH", 
  "34" = "NJ", "35" = "NM", "36" = "NY", "37" = "NC", "38" = "ND", 
  "39" = "OH", "40" = "OK", "41" = "OR", "42" = "PA", "44" = "RI", 
  "45" = "SC", "46" = "SD", "47" = "TN", "48" = "TX", "49" = "UT", 
  "50" = "VT", "51" = "VA", "53" = "WA", "54" = "WV", "55" = "WI", 
  "56" = "WY", "72" = "PR"
)



#ADD
# Create a named vector with state codes as names and full state names as values
state_codes_named <- setNames(state_jurisdictions, state_codes)
print(state_codes_named)


# 2. Function to create adjacency matrix from each CSV
create_adjacency_matrix <- function(file_path) {
  df_mobility <- read_csv(file_path)
  
  adj_matrix <- df_mobility %>%
    select(geoid_d, geoid_o, visitor_flows) %>%  # Switched _d and _o
    pivot_wider(names_from = geoid_o, values_from = visitor_flows, values_fill = 0) %>%
    column_to_rownames("geoid_d") %>%
    as.matrix()
  
  # Ensure numeric matrix and consistent row/column names
  adj_matrix <- apply(adj_matrix, 2, as.numeric)
  rownames(adj_matrix) <- colnames(adj_matrix)  # Now rows = destinations, cols = origins
  
  
  return(adj_matrix)
}


# 3. Read and convert all CSVs into adjacency matrices
matrices_list <- lapply(csv_files, create_adjacency_matrix)

# 4. Sum all matrices element-wise
sum_matrix <- Reduce(`+`, matrices_list)

# 5. Average adjacency matrix
average_matrix_raw <- sum_matrix/length(matrices_list)

average_matrix <- sum_matrix/length(matrices_list)

# 6. View or save the average matrix
print(average_matrix)


#INSPECT
summary((as.vector(average_matrix))) 

diag(average_matrix) <- 0

summary((as.vector(average_matrix))) 


#***********************************************
#* ADD CITIES & COUNTIE
city_jurisdictions <- c(
  "3653" = "NewYorkCity", "4254" = "Philadelphia", "6055" = "LA", "6056" = "SanDiego"
)

# Add city rows and columns by copying state values
+-*-/
#NB
average_matrix_with_cities <- add_cities_to_matrix(average_matrix, city_jurisdictions, state_jurisdictions)

#*****************************************************
# DATAFRAME
df_adj <- melt(average_matrix_with_cities)
colnames(df_adj) <- c("Row", "Column", "Value")

# Ensure Row and Column are character, then replace codes with state/city names
df_adj$Row <- as.character(df_adj$Row)
df_adj$Column <- as.character(df_adj$Column)

# Combine state and city jurisdictions
all_jurisdictions <- c(state_jurisdictions, city_jurisdictions)

df_adj$Row <- ifelse(df_adj$Row %in% names(all_jurisdictions), all_jurisdictions[df_adj$Row], df_adj$Row)
df_adj$Column <- ifelse(df_adj$Column %in% names(all_jurisdictions), all_jurisdictions[df_adj$Column], df_adj$Column)

# Convert back to factors with correct ordering
df_adj$Row <- factor(df_adj$Row, levels = rev(unique(df_adj$Row)))
df_adj$Column <- factor(df_adj$Column, levels = unique(df_adj$Column))

# Print the resulting dataframe
print(df_adj)

#SAVE 
file_name = 'adj_matrix_w_cities.rds'
saveRDS(average_matrix_with_cities, paste0(DATA_FINAL_FOLDER, file_name))

file_name = 'df_adj_w_cities.rds'
saveRDS(df_adj, paste0(DATA_FINAL_FOLDER, file_name))

#MANUALLY ADD LINKS


#************************************************************************************************
# SCALED
#*************************************

scaled_adj <- average_matrix_with_cities/ rowSums(average_matrix_with_cities)


#**************************************************
#* RENAME ACCORDING TO STATE_ID ORDERED

rename_average_matrix <- function(average_matrix_with_cities, adj_matrix) {
  # Check if matrices have the same dimensions
  if (nrow(average_matrix_with_cities) != nrow(adj_matrix) ||
      ncol(average_matrix_with_cities) != ncol(adj_matrix)) {
    stop("Matrices must have the same dimensions")
  }
  
  # Rename rows and columns
  rownames(average_matrix_with_cities) <- rownames(adj_matrix)
  colnames(average_matrix_with_cities) <- colnames(adj_matrix)
  
  return(average_matrix_with_cities)
}

# Assuming average_matrix_with_cities and adj_matrix are your matrices
adj_matrix_cities <- rename_average_matrix(average_matrix_with_cities, adj_matrix)

# Print the renamed matrix (optional)
print(adj_matrix_cities)

scaled_adj_cities <- average_matrix_with_cities/ rowSums(average_matrix_with_cities)

#SAVE 
file_name = 'adj_matrix_w_cities_name_correct.rds'
saveRDS(adj_matrix_cities, paste0(DATA_FINAL_FOLDER, file_name))

#SAVE SCALED 
file_name = 'adj_matrix_mobility_w_cities_scaled.rds'
saveRDS(scaled_adj_cities, paste0(DATA_FINAL_FOLDER, file_name))


#*************************************
# FIND MAX COLUMNS
#*************************************

find_max_columns <- function(matrix) {
  max_columns <- apply(matrix, 1, function(row) {
    max_val <- max(row)
    max_col_index <- which(row == max_val)
    return(colnames(matrix)[max_col_index])
  })
  return(max_columns)
}

# Assuming average_matrix_raw is your matrix
max_columns_result <- find_max_columns(average_matrix_raw) 
max_columns_result <- find_max_columns(average_matrix) 

# Print the result
print(max_columns_result)

df_max = data.frame(max_columns_result)

#INCORPORATE COUNTIES!1 


#*******************
#DATAFRAME
# 
# df <- melt(average_matrix)
# colnames(df) <- c("Row", "Column", "Value")
# 
# # Ensure Row and Column are character, then replace codes with state names
# df$Row <- as.character(df$Row)
# df$Column <- as.character(df$Column)
# 
# #State Jurisdictions
# df$Row <- ifelse(df$Row %in% names(state_jurisdictions), state_jurisdictions[df$Row], df$Row)
# df$Column <- ifelse(df$Column %in% names(state_jurisdictions), state_jurisdictions[df$Column], df$Column)
# 
# # Convert back to factors with correct ordering
# df$Row <- factor(df$Row, levels = rev(unique(df$Row)))
# df$Column <- factor(df$Column, levels = unique(df$Column))


#State Codes 
#df$Row <- ifelse(df$Row %in% names(state_codes), state_codes[df$Row], df$Row)
#df$Column <- ifelse(df$Column %in% names(state_codes), state_codes[df$Column], df$Column)




#**********************************************************************
#* PLOT

# Define thresholds (6 breaks) and corresponding range labels (5 labels)
breaks <- c(0, 100, 1000, 10000, 100000, max(df$Value))
labels <- c("0-100", "101-1k", "1k-10k", "10k-100k", ">100k")  # One less than breaks

# Heatmap with accurate legend
heatmap_colors <- scale_fill_stepsn(
  colors = c("lightyellow", "yellow2", "darkorange2", "red1", "#000000"),  # Hex black
  values = breaks / max(df_adj$Value),
  breaks = breaks[-length(breaks)],
  labels = labels,
  limits = c(0, max(df_adj$Value)),
  name = "Visitors"
)

# Plot
ggplot(df_adj, aes(x = Column, y = Row, fill = Value)) +
  geom_tile(color = NA) +
  heatmap_colors +
  theme_minimal() +
  scale_x_discrete(expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1, size = 12),
    axis.text.y = element_text(size = 12),
    axis.title.x = element_text(size = 14),
    axis.title.y = element_text(size = 14),
    plot.title = element_text(size = 16, face = "bold"),
    panel.grid = element_blank()
  ) +
  labs(
    title = "US States Adjacency Matrix Heatmap - Average Weekly Mobility Data 2019",
    x = "Origin State",
    y = "Destination State",
    fill = "Visitors"
  )

#*************************************************
#GREATER THAN 500K
# Define new breaks and labels for 6 categories
breaks <- c(0, 100, 1000, 10000, 100000, 500000) #, max(df$Value))  # One more break
labels <- c("0-100", "101-1k", "1k-10k", "10k-100k", "100k-500k", ">500k")  # 6 labels

# Heatmap with accurate legend
heatmap_colors <- scale_fill_stepsn(
  colors = c("lightyellow", "yellow2", "darkorange2", "red1", "brown", "#000000"),  # Colors for the 6 categories
  values = scales::rescale(breaks),  # Rescale breaks to [0, 1] for consistent color scaling
  breaks = breaks,  # Use the exact breaks without removing any elements
  labels = labels,  # Corresponding labels for each break
  limits = c(0, max(df$Value)),  # Ensure that the scale covers the entire range of values
  name = "Visitors"
)

# Plot
ggplot(df, aes(x = Column, y = Row, fill = Value)) +
  geom_tile(color = NA) +
  heatmap_colors +
  theme_minimal() +
  scale_x_discrete(expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1, size = 12),
    axis.text.y = element_text(size = 12),
    axis.title.x = element_text(size = 14),
    axis.title.y = element_text(size = 14),
    plot.title = element_text(size = 16, face = "bold"),
    panel.grid = element_blank()
  ) +
  labs(
    title = "US States Adjacency Matrix Heatmap",
    x = "Origin State",
    y = "Destination State",
    fill = "Visitors"
  )


##*******************************************************************************************
# CALIFORNIA
#********************************************************************************************

#state_codes #2
state_codes2 <- c(
  "01" = "AL", "02" = "AK", "04" = "AZ", "05" = "AR", "06" = "CA", 
  "08" = "CO", "09" = "CT", "10" = "DE", "11" = "DC", "12" = "FL", 
  "13" = "GA", "15" = "HI", "16" = "ID", "17" = "IL", "18" = "IN", 
  "19" = "IA", "20" = "KS", "21" = "KY", "22" = "LA", "23" = "ME", 
  "24" = "MD", "25" = "MA", "26" = "MI", "27" = "MN", "28" = "MS", 
  "29" = "MO", "30" = "MT", "31" = "NE", "32" = "NV", "33" = "NH", 
  "34" = "NJ", "35" = "NM", "36" = "NY", "37" = "NC", "38" = "ND", 
  "39" = "OH", "40" = "OK", "41" = "OR", "42" = "PA", "44" = "RI", 
  "45" = "SC", "46" = "SD", "47" = "TN", "48" = "TX", "49" = "UT", 
  "50" = "VT", "51" = "VA", "53" = "WA", "54" = "WV", "55" = "WI", 
  "56" = "WY", "72" = "PR"
)

# Extract the row for California ('CA') 
ca_row <- average_matrix["06", ]
df_ca <- data.frame(State = names(ca_row), Value = ca_row)
df_ca$State <- ifelse(df_ca$State %in% names(state_codes2), state_codes2[df_ca$State], df_ca$State)
#df_ca <- df_ca %>% arrange(desc(Value))
print(df_ca)

#COLOURS
breaks <- c(0, 100, 1000, 10000, 100000, max(df$Value))
labels <- c("0-100", "101-1k", "1k-10k", "10k-100k", ">100k")  # One less than breaks

#PLOT
ggplot(df_ca, aes(x = reorder(State, -Value), y = Value, fill = Value)) +
  geom_bar(stat = "identity") +
  scale_fill_stepsn(
    colors = c("lightyellow", "yellow2", "darkorange2", "red1", "#000000"),
    values = breaks / max(df$Value),
    breaks = breaks[-length(breaks)],
    labels = labels,
    limits = c(0, max(df$Value)),
    name = "Visitors",
    guide = guide_coloursteps(
      barheight = unit(4, "cm"),       # Increases space between labels
      barwidth = unit(0.8, "cm"),      # Adjust width
      label.position = "right",        # Labels to the right of colors
      label.vjust = 0.5                # Fine-tune vertical label alignment
    )
  ) +
  theme_minimal() +
  labs(
    title = "Average weekly mobility (visitors) into California in 2019",
    x = "Origin State",
    y = "Average number of weekly visitors"
  ) +
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1, size = 14),
    axis.text.y = element_text(size = 14),
    axis.title.x = element_text(size = 16),
    axis.title.y = element_text(size = 16),
    plot.title = element_text(size = 20, face = "bold"),
    plot.margin = margin(1, 1, 1, 1)
  )

#Version 1
ggplot(df_ca, aes(x = reorder(State, -Value), y = Value, fill = Value)) +
  geom_bar(stat = "identity") +
  scale_fill_stepsn(
    colors = c("lightyellow", "yellow2", "darkorange2", "red1", "#000000"),  # Hex black
    values = breaks / max(df$Value),
    breaks = breaks[-length(breaks)],
    labels = labels,
    limits = c(0, max(df$Value)),
    name = "Visitors",
  ) +
  theme_minimal() +
  labs(
    title = "Mobility Data into California (CA)",
    x = "Origin State",
    y = "Visitors"
  ) +
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1, size = 12),
    axis.text.y = element_text(size = 12),
    axis.title.x = element_text(size = 14),
    axis.title.y = element_text(size = 14),
    plot.title = element_text(size = 16, face = "bold"),
    plot.margin = margin(1, 1, 1, 1)
  )

#plot

#CALI
df_ca_sorted = df_ca[order(df_ca$Value, decreasing = TRUE), ]
