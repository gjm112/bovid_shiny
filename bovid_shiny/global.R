source("./code/inverse_exp_coord_fixed.R")
library(Momocs)
library(fdasrvf)
library(tidyverse)
library(area)
#I need to upload the means of each tribe.  
#And the fitted classification models.  

#Load the means 
load("./data/mean_list_overall.RData")
load("./data/rf_models.RData")


