
library(Matrix)
library(tidyverse)


# MRIO Table -------------------------------

mr_sup <- readRDS("/mnt/nfs_fineprint/tmp/forbio/mr_sup_c.rds")
mr_use <- readRDS("/mnt/nfs_fineprint/tmp/forbio/mr_use.rds")
Y <- readRDS("/mnt/nfs_fineprint/tmp/forbio/Y.rds")

# Carbon allocation
trans <- lapply(mr_sup, function(x) {
  out <- as.matrix(x / rowSums(x))
  out[!is.finite(out)] <- 0 # See Issue #75
  return(as(out, "Matrix"))
})

Z <- mapply(function(x, y) {
  x %*% y
}, x = mr_use, y = trans)

Z <- lapply(Z, round)


# Derive total output X ---------------------------------------------

X <- mapply(function(x, y) {
  rowSums(x) + rowSums(y)
}, x = Z, y = Y)


# Store X, Z variables ---------------------------------------------
saveRDS(Z, "/mnt/nfs_fineprint/tmp/forbio/Z.rds")
saveRDS(X, "/mnt/nfs_fineprint/tmp/forbio/X.rds")
