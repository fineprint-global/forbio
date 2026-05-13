
library("data.table")
library("tidyverse")
library("Matrix")
source("R/01_tidy_functions.R")

regions <- fread("inst/regions.csv")
regions <- regions[forbio==TRUE]
items <- fread("inst/items.csv")[1:23]


# Land use ---------------------------------------------------------------------





# Biodiversity ---------------------------------------------------------------------






# Store results ------------------------------------------------------

saveRDS(extensions, "/mnt/nfs_fineprint/tmp/forbio/E.rds")

