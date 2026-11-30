#INLA MODEL
library(INLA) 
library(spdep)
library(dplyr)
library(ggplot2)

#FOLDER
RESULTS_FOLDER <- "C:/Users/h2cra/OneDrive/Documents/UCSD/PROJECTS/Project_2_Mpox/Results/Model_spatial/"

#*************************************
#MODEL 
hyper.bym <- list(
  prec.unstruct = list(param = c(0.001, 0.001)), # Unstructured component
  prec.spatial = list(param = c(0.001, 0.001)) # Structured component
)

hyper.rw1 <- list(prec = list(param = c(0.001, 0.001))) #Mean = 1, Variance = 1000

hyper.iid <- list(prec = list(param = c(0.001, 0.001))) #Mean = 1, Variance = 1000

#MODEL SETUP
# Create Week_Number1 (duplicate of Week_Number)
data_mpox_with_msm$Week_Number1 <- data_mpox_with_msm_orig$Week_Number

# Create State_ID.Week_Number (interaction variable)
data_mpox_with_msm$State_ID_Week_Number <- interaction(data_mpox_with_msm_orig$State_ID, data_mpox_with_msm_orig$Week_Number)

formula3 <- Cases ~ 1 +
  f(State_ID, model = "bym", graph = adj_matrix, hyper = hyper.bym) +
  f(Week_Number, model = "rw1", hyper = hyper.rw1) +
  f(Week_Number1, model = "iid", hyper = hyper.iid) +
  f(State_ID_Week_Number, model = "iid", hyper = hyper.iid)


#RUN MODEL
inla_res3 <- inla(
  formula3, 
  family = "poisson",
  data = data_mpox_with_msm,  #data_mpox_with_msm_orig
  E = Ei,  # Ensure this makes sense for your expected cases
  control.predictor = list(compute = TRUE), 
  control.compute = list(return.marginals.predictor = TRUE)  # Correct argument
)


#*****************
#Model 1
hyper_params_priors <- list(prec = list(param = c(0.001, 0.001)))

#Model
formula <- Cases~ 1 + 
  f(Week_Number, model = "rw1",  constr = TRUE, hyper = list(prec = list(param = c(0.001, 0.001)))) + 
  f(State_ID, model = "besag", graph = adj_matrix, hyper = hyper_params_priors)

#RUN MODEL
inla_res <- inla(
  formula, 
  family = "poisson",
  data = data_mpox_with_msm_orig, 
  E = Ei,  # Ensure this makes sense for your expected cases
  control.predictor = list(compute = TRUE), 
  control.compute = list(return.marginals.predictor = TRUE)  # Correct argument
)





#MODEL PREP DATA TO DO
#1. ADD GEO-LOCATION OF 4 NEW CITIES (MAKE SURE NUMBERING CORRECT)
#2. ADD MSM POPULATION (MAKE SURE NUMBERING CORRECT)

#RUN MODEL :) 