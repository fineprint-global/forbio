
library("data.table")
library("tidyverse")
library("Matrix")
source("R/01_tidy_functions.R")

regions <- fread("inst/regions.csv")
regions <- regions[forbio==TRUE]
items <- fread("inst/items.csv")[1:23]


# Land use ---------------------------------------------------------------------
prim_biodiv <- read_csv("input/FRA_Years_variables/3a_prim_biodiv_2026-05-13.csv")
forestArea <- read_csv("input/FRA_Years_variables/1a_forestArea_2026-05-13.csv")
plantedForest <- read_csv("input/FRA_Years_variables/1b_plantedForest_2026-05-13.csv")

# interpolate years


# estimate forestry area
forestry_area <- min((forestArea - prim_biodiv), plantedForest).




# Biodiversity ---------------------------------------------------------------------

# match with CFs





# Store results ------------------------------------------------------

saveRDS(extensions, "/mnt/nfs_fineprint/tmp/forbio/E.rds")

