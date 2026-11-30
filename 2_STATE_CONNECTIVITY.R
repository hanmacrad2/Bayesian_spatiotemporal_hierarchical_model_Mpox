#SPATIAL CONNECTIVITY BETWEEN STATES

# Load libraries (SEE Library installs at end of page)
library(sf)
library(sp)
library(tigris)
library(spdep)

#FOLDERS
RESULTS_FOLDER <- "C:/Users/h2cra/OneDrive/Documents/UCSD/PROJECTS/Project_2_Mpox/Model_Results/SPATIAL_RESULTS/"
DATA_FINAL_FOLDER <- "C:/Users/h2cra/OneDrive/Documents/UCSD/PROJECTS/Project_2_Mpox/Data/Data_final/"

#DATA LOAD
data_file_name2 = 'data_mpox_with_state_mapping.rds'
data_mpox_with_state_mapping = readRDS(paste0(DATA_FINAL_FOLDER, data_file_name2))


#**********************************************
#FORMATTING

# Step 1: Load US states as simple features (sf object)
#CENSUS BUREAU
us_states <- states(cb = TRUE, year = 2022)  # Download Census Bureau's cartographic boundaries

#REPLACE GAPS
us_states$NAME <- gsub(" ", "", us_states$NAME)

#FILTER
#us_states <- us_states[us_states$NAME %in% unique(data_mpox$Jurisdiction), ]
us_states <- us_states[us_states$NAME %in% unique(data_mpox_with_msm$Jurisdiction), ]

# Check if any extra jurisdictions remain
extra_states <- setdiff(unique(us_states$NAME), unique(data_mpox_with_msm$Jurisdiction))
print(extra_states)  # Should return character(0) if filtering was successful
#NUMBER: 52 (50 + DC + PEURTO RICO)

#ORDER BY GEOID
us_states <- us_states %>%
  dplyr::arrange(NAME)  # Sort in ascending alphabetical order

#STATE-ID CODE SHOULD MATCH THROUGHOUT (1-56 IN ALPHABETICAL ORDER)
#Add State_ID
us_states$State_ID = seq_along(us_states$GEOID)

#******************************************
#*
#* ADD GEO-LOCATIONS OF ADDITIONAL CITIES
#* 
#* ****************************************

#ADD PHILLY + NYC + LA + SS

#NYC #53
# Duplicate the row for NewYork and rename it to NewYorkCity
new_york_city <- us_states[us_states$NAME == "NewYork", ]
new_york_city$NAME <- "NewYorkCity"  # Change name
new_york_city$State_ID = length(us_states$GEOID) + 1

#ADD
us_states <- rbind(us_states, new_york_city)

#PHILLY #54
# Duplicate the row for Pennsylvania and rename it to Philadelphia
philadelphia <- us_states[us_states$NAME == "Pennsylvania", ]
philadelphia$NAME <- "Philadelphia"  # Change name
philadelphia$State_ID = length(us_states$GEOID) + 1
#ADD
us_states <- rbind(us_states, philadelphia)

#ADD LA #55
# Duplicate the row for California and rename it to NewYorkCity
la_county <- us_states[us_states$NAME == "California", ]
la_county$NAME <- "LA"  # Change name
la_county$State_ID = length(us_states$GEOID) + 1
#ADD
us_states <- rbind(us_states, la_county)

#San Diego #56
sd_county <- us_states[us_states$NAME == "California", ]
sd_county$NAME <- "SanDiego"  # Change nam
sd_county$State_ID = length(us_states$GEOID) + 1
#ADD
us_states <- rbind(us_states, sd_county)

# Set the row names to match the State_ID column
rownames(us_states) <- us_states$State_ID

# Check if they were added
unique(us_states$NAME)


#*************************************
#CONVERT
# Step 2: Convert to SpatialPolygons
us_states_sp <- as(us_states, "Spatial")

# Step 3: Generate adjacency list using poly2nb
nb_list <- poly2nb(us_states_sp)

#ADJACENCY MATRIX
# Step 4: Convert to adjacency matrix 
adj_matrix <- nb2mat(nb_list, style = "B", zero.policy = TRUE)

# Step 5: Plot to check
plot(us_states_sp, border = "gray")
plot(nb_list, coordinates(us_states_sp), add = TRUE, col = "red")

# Print adjacency matrix
print(adj_matrix)

#**************
#SAVE ADJ_MATRIX
file_name = 'adj_matrix_us.rds'
saveRDS(adj_matrix, paste0(DATA_FINAL_FOLDER, file_name))


#1. STATE_MAPPING
state_mapping <- data.frame(
  Jurisdiction = us_states$NAME,
  State_ID = us_states$State_ID
)

#CHECK
identical(us_states$State_ID, state_mapping$State_ID)


#*********************************
#MERGE! 
# Step 2: Merge the state IDs into data_mpox based on the Jurisdiction column
data_mpox <- merge(data_mpox, state_mapping, by = 'Jurisdiction')


#ORDER BY STATE_ID Jurisdiction
data_mpox <- data_mpox %>%
  dplyr::arrange(State_ID) #desc(

#SAVE RDS STEP 2
data_file_name2 = 'data_mpox_with_state_mapping.rds'
saveRDS(data_mpox, paste0(DATA_FINAL_FOLDER, data_file_name2))

#LOAD
data_file_name2 = 'data_mpox_with_state_mapping.rds'
data_mpox = readRDS(paste0(DATA_FINAL_FOLDER, data_file_name2))

data_mpox_safe = data_mpox

#FINISHED QED
#*****************************************************************************************
# Check the result to ensure the new ID column is added
head(data_mpox)

# Step 3: Add the same IDs to us_states
#us_states <- merge(us_states, state_mapping, by.x = "NAME", by.y = "NAME", all.x = TRUE)

# Check the result to ensure the new ID column is added
#head(us_states)














#****************************************************
#DATA MATCH
# Sort us_states$NAME alphabetically
us_states$NAME <- sort(us_states$NAME)

# Convert us_states$NAME to a factor, sorting it alphabetically
us_states$NAME <- factor(us_states$NAME, levels = sort(unique(us_states$NAME)))

# Convert data_mpox$Jurisdiction to a factor with levels sorted alphabetically
data_mpox$Jurisdiction <- factor(data_mpox$Jurisdiction, levels = sort(unique(us_states$NAME)))

# Check if both factors are in the same order
all(levels(data_mpox$Jurisdiction) == levels(us_states$NAME))


#CONVERT JURISDICTION TO ID (NUMERIC)
# Step 1: Create a mapping of states to IDs (1-54)
state_names <- sort(unique(data_mpox$Jurisdiction))  # Sorted list of unique states in data_mpox
state_ids <- 1:length(state_names)  # Create IDs from 1 to 54

# Create a data frame mapping each state to its ID
state_mapping <- data.frame(
  NAME = state_names,
  State_ID = state_ids
)

# Step 2: Merge the state IDs into data_mpox based on the Jurisdiction column
data_mpox <- merge(data_mpox, state_mapping, by.x = "Jurisdiction", by.y = "NAME", all.x = TRUE)

# Check the result to ensure the new ID column is added
head(data_mpox)

# Step 3: Add the same IDs to us_states
us_states <- merge(us_states, state_mapping, by.x = "NAME", by.y = "NAME", all.x = TRUE)

# Check the result to ensure the new ID column is added
head(us_states)


# Install necessary packages if not already installed
if (!requireNamespace("sf", quietly = TRUE)) install.packages("sf")
if (!requireNamespace("sp", quietly = TRUE)) install.packages("sp")
if (!requireNamespace("tigris", quietly = TRUE)) install.packages("tigris")
if (!requireNamespace("spdep", quietly = TRUE)) install.packages("spdep")