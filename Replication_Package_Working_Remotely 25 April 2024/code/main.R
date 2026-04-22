#### ----------------------- Set-up -------------------------------------- ######
rm(list=ls())
closeAllConnections()

# Set the working directory to be the current folder 
# setwd(wd)
data.path <- "data"
derived.data.path <- "data/derived"
output.path <- "output"

# switches
show_views <- F

# graphing utilities
source("code/prep_for_images_and_tables.R")

#### ----------------------- analysis -------------------------------------- ######
ptm <- proc.time()
source("code/prep_sample_restrictions.R", echo = T)
source("code/main_rf.R", echo=T)
source("code/main_model.R", echo=T)
source("code/online_rf.R", echo=T)
source("code/online_context.R", echo = T)
proc.time() - ptm
