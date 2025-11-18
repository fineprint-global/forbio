
library(Matrix)
library(parallel)
library(data.table)
library(tidyverse)

agg <- function(x) { as.matrix(x) %*% sapply(unique(colnames(x)),"==",colnames(x)) }


# MRIO Table -------------------------------

mr_sup <- readRDS("/mnt/nfs_fineprint/tmp/forbio/mr_sup_c.rds")
mr_use <- readRDS("/mnt/nfs_fineprint/tmp/forbio/mr_use.rds")
Y <- readRDS("/mnt/nfs_fineprint/tmp/forbio/Y.rds")


# --- Step 1: Normalize supply (industry shares of products) ---
trans <- mclapply(mr_sup, function(x) {
  rs <- rowSums(x)                # row sums (industry outputs)
  rs[rs == 0] <- 1                # avoid division by zero
  out <- x
  out@x <- out@x / rs[out@i + 1]
  out
}, mc.cores = detectCores() - 2)

# --- Step 2: Compute symmetric product × product tables ---
Z <- mcmapply(function(use, trans) {
  out <- use %*% trans
  out[!is.finite(out)] <- 0  # just in case
  out
}, mr_use, trans, SIMPLIFY = FALSE, mc.cores = detectCores() - 2)


Z <- lapply(Z, round)


# Derive total output X ---------------------------------------------

X <- mapply(function(x, y) {
  rowSums(x) + rowSums(y)
}, x = Z, y = Y)


# Store X, Z variables ---------------------------------------------
saveRDS(Z, "/mnt/nfs_fineprint/tmp/forbio/Z.rds")
saveRDS(X, "/mnt/nfs_fineprint/tmp/forbio/X.rds")
