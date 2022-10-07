library("data.table")
library("tidyverse")
library("Matrix")

years <- 1997:2017

# Read Z and Y
Z <- readRDS("/mnt/nfs_fineprint/tmp/forbio/Z.rds")
Y <- readRDS("/mnt/nfs_fineprint/tmp/forbio/Y.rds")

# Read carbon cf
carbon_cf <- fread("inst/cf_carbon_tidy.csv")

for (year in years) {
  Z[[as.character(year)]] <- Z[[as.character(year)]] * carbon_cf$cf
  Y[[as.character(year)]] <- Y[[as.character(year)]] * carbon_cf$cf
}

# Derive total output X ---------------------------------------------

X <- mapply(function(x, y) {
  rowSums(x) + rowSums(y)
}, x = Z, y = Y)



# Store X, Y, Z variables
saveRDS(X, "/mnt/nfs_fineprint/tmp/forbio/X_carbon.rds")
saveRDS(Y, "/mnt/nfs_fineprint/tmp/forbio/Y_carbon.rds")
saveRDS(Z, "/mnt/nfs_fineprint/tmp/forbio/Z_carbon.rds")