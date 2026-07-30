
library(tidyverse)
library(data.table)
library(Matrix)
library(networkD3)
source("R/16_footprint_functions.R")


# Read data ---------------------------------------------------------------------
io <- fread(file="/mnt/nfs_fineprint/tmp/forbio/io_labels.csv")
su <- fread(file="/mnt/nfs_fineprint/tmp/forbio/su_labels.csv")
fd <- fread(file="/mnt/nfs_fineprint/tmp/forbio/fd_labels.csv")
regions <- fread(file="/mnt/nfs_fineprint/tmp/forbio/regions.csv")
Z <- readRDS("/mnt/nfs_fineprint/tmp/forbio/Z.rds")
Y <- readRDS("/mnt/nfs_fineprint/tmp/forbio/Y.rds")
X <- readRDS("/mnt/nfs_fineprint/tmp/forbio/X.rds")
E <- readRDS("/mnt/nfs_fineprint/tmp/forbio/E.rds")
items <- fread("inst/items.csv")[1:23]


# Set parameter ---------------------------------------------------------------------
# define year
yr <- 2024

L <- readRDS(paste0("/mnt/nfs_fineprint/tmp/forbio/L_",yr,".rds"))
Xi <- X[, as.character(yr)]
Yi <- Y[[as.character(yr)]]
Zi <- Z[[as.character(yr)]]
Ei <- E[[as.character(yr)]]


# calculate footprints ------------------------
# area <- "Austria"
# final_demand <- rowSums(Yi[, fd$area==area])
final_demand <- rowSums(Yi[, fd$EU==TRUE])

extensions <- colnames(Ei[,c(8,9,12,15)])


results <- data.table()

for(ext in extensions){
  print(ext)
  RMC <- RM(extension = unlist(Ei[,..ext]), data_vector = final_demand, indicator = "RMC", area = "EU27")
  results <- rbindlist(list(results,RMC))
}




# plot sankey diagram ------------------------
sankey(results, ext = "ibif_LU")







