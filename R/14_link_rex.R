# Link the FORBIO database with Resolved EXIOBASE (REX) version 3
library(RhpcBLASctl)
library(Matrix)
library(parallel)
library(data.table)

##  aggregate columns of a matrix by their name -------
agg <- function(x) { x <- as.matrix(x) %*% sapply(unique(colnames(x)),"==",colnames(x));  return(x) }

# Set number of threads
blas_set_num_threads(10)

# File paths
basic_input_path <- file.path("inst/forbio-rex")
rex3_path <- file.path("/mnt/nfs_fineprint/tmp/rex/")
forbio_path <- file.path("/mnt/nfs_fineprint/tmp/forbio")
output_path <- file.path("/mnt/nfs_fineprint/tmp/forbio/forbio-rex")

# Load data
sup <- read.csv(file.path(basic_input_path, "forbio-rex3_sup.csv"))
use <- read.csv(file.path(basic_input_path, "forbio-rex3_use.csv"))
conc <- read.csv(file.path(basic_input_path, "forbio_rex3_reg.csv"))
conc$rex_code[is.na(conc$rex_code)] <- 190

as_matrix <- function(x) {
  y <- as.matrix(sapply(x[4:ncol(x)], as.numeric)) # Takes information from the 5th column to the last one, I guess the code, name, and total are excluded so only the data
  y_rowSums <- rowSums(y, na.rm = TRUE) # For every row in matrix y, it calculates the sum of that row while ignoring NA values
  if(!all(x[["Total"]] == y_rowSums)) stop() # This line checks if a column named "Total" in the input x matches the calculated row sums of the matrix y.
  y[is.na(y)] <- 0 # Any NA (Not Available or missing) values in the matrix y are replaced with zeros.
  dimnames(y) <- NULL # This removes the row and column names (if any) from the matrix y.
  Matrix(y)
}


Sup <- as_matrix(dplyr::distinct(sup))
Use <- as_matrix(dplyr::distinct(use))
Cou_NA <- sparseMatrix(i = conc$forbio_code, j = conc$rex_code) * 1
Cou <- Cou_NA[, 1:189]


# hybridise function
hybridise <- function(Sup, Use, Cou, Y, Z) {
  require(Matrix)
  num_regions_REX <- 189
  num_sectors_REX <- 163
  num_regions_FORBIO <- 220
  
  Tec <- mclapply(1:num_regions_REX, function(i) {
    tmp <- Matrix(0, nrow = num_sectors_REX, ncol = num_sectors_REX)
    for (j in 1:num_regions_REX) {
      tmp <- tmp + Z[(1 + num_sectors_REX * (j - 1)):(num_sectors_REX * j),
                     (1 + num_sectors_REX * (i - 1)):(num_sectors_REX * i)]
    }
    tmp
  }, mc.cores = detectCores()-2)
  
  Oth <- Y %*% Cou
  nprod <- nrow(Oth) / num_regions_FORBIO
  
  T <- mclapply(1:num_regions_REX, function(i) {
    tmp <- Sup %*% Tec[[i]] * Use
    tmp <- tmp / rowSums(tmp)
    tmp[is.na(tmp)] <- 0
    tmp
  }, mc.cores = detectCores()-2)
  
  B <- Matrix(0, nrow = num_regions_FORBIO * nprod, ncol = num_regions_REX * num_sectors_REX, sparse = TRUE)
  for (i in 1:num_regions_REX) {
    B[, (1 + num_sectors_REX * (i - 1)):(num_sectors_REX * i)] <-
      do.call(rbind, replicate(num_regions_FORBIO, T[[i]], simplify = FALSE)) * Oth[, i]
  }
  
  B
}


# Start timer for the entire script
start_time_total <- Sys.time()

years <- 1995:2022

year <- 2022

Y_forbio_all <- readRDS(file.path(forbio_path, paste0("Y.rds")))

for(year in years){
  print(year)
  
  Y_forbio <- Y_forbio_all[[as.character(year)]]
  # separate Y_energy and Y_material
  Y_energy <- Y_forbio[, grepl("energy_use", colnames(Y_forbio))]
  Y_forbio <- Y_forbio[, grepl("material_use", colnames(Y_forbio))]
  colnames(Y_forbio) <- sub("_.*", "", colnames(Y_forbio))
  Z_rex <- readRDS(file.path(rex3_path, paste0("REX3_", year, "/Z.rds")))
  Y_rex <- readRDS(file.path(rex3_path, paste0("REX3_", year, "/Y.rds")))
  labels_rex <- read.csv(file.path(rex3_path, "rex3_io_labels.csv"), header = FALSE)
  colnames(labels_rex) <- c("area", "sector")
  
  # calculate Y_shares for REX sectors
  rownames(Y_rex) <- labels_rex$sector
  Y_rex_agg <- t(agg(t(Y_rex)))
  rownames(Z_rex) <- labels_rex$sector
  Z_rex_agg <- t(agg(t(Z_rex)))
  x_rex <- rowSums(Z_rex_agg) + rowSums(Y_rex_agg)
  Y_rex_shares <- Y_rex_agg / x_rex
  colnames(Y_rex_shares) <- seq(1, ncol(Y_rex_shares))
  
  # align the columns of Y_rex_shares to match those of Y_forbio
  # Step 1: Add missing columns to Y_rex_shares
  for (i in conc$forbio_code) {
    if (!(conc$rex_code[conc$forbio_code == i] %in% colnames(Y_rex_shares))) {
      Y_rex_shares <- cbind(Y_rex_shares, rep(1, nrow(Y_rex_shares)))
      colnames(Y_rex_shares)[ncol(Y_rex_shares)] <- as.character(i)
    }
  }
  # Step 2: Reorder Y_rex_shares columns to match Y_forbio
  matched_rex_codes <- conc$rex_code[match(colnames(Y_forbio), conc$forbio_code)]
  Y_rex_shares <- Y_rex_shares[, matched_rex_codes, drop = FALSE]
  # Step 3: Rename Y_rex_shares columns to match Y_forbio
  colnames(Y_rex_shares) <- colnames(Y_forbio)
  
  # align Y_rex_shares with Y_forbio according to the sup table 
  indices <- as.integer(unlist(apply(Sup, 1, function(row) {
    index <- which(row == 1)
    # If there is no '1', return NA, otherwise return the index
    if (length(index) == 0) { return(NA)
    } else { return(index) }
  })))
  
  # make Y_hh
  Y_rex_shares <- t(sapply(indices, function(idx) {
    if (!is.na(idx)) Y_rex_shares[idx, ] else rep(0, ncol(Y_rex_shares))
  }))
  Y_rex_shares <- kronecker(matrix(1, 220, 1), Y_rex_shares)
  Y_rex_shares[!is.finite(Y_rex_shares)] <- 0
  Y_hh <- Y_forbio * Y_rex_shares
  Y_forbio_ex_hh <- Y_forbio - Y_hh
  saveRDS(Y_hh, file.path(forbio_path, paste0("Y_hh_", year, ".rds")))
  saveRDS(Y_energy, file.path(forbio_path, paste0("Y_energy_", year, ".rds")))
  saveRDS(Y_forbio_ex_hh, file.path(forbio_path, paste0("Y_material_", year, ".rds")))
  
  Z_b <- hybridise(Sup, Use, Cou, Y_forbio_ex_hh, Z_rex)
  saveRDS(Z_b, file.path(output_path, paste0("Z_b_", year, ".rds")))
  
  rm(Y_forbio, Z_rex, Y_rex, Z_b)
  gc()
  
}

# End timer for the entire script
end_time_total <- Sys.time()
cat("Total Execution Time: ", difftime(end_time_total, start_time_total, units = "mins"), "mins\n")




# invert B quadrant

# Block matrix inversion:
# B^-1 = -(A - BD^-1C)^-1 BD^-1
# for C = 0 -->  B^-1 = -A^-1 BD^-1
# A ... Leontief matrix of FORBIO
# B ... Leontief matrix of B quadrant (link matrix between FORBIO and REX)
# D ... Leontief matrix of REX

for(year in years){
  print(year)
  
  # read files
  Z_rex <- readRDS(file.path(rex3_path, paste0("REX3_", year, "/Z.rds")))
  Y_rex <- readRDS(file.path(rex3_path, paste0("REX3_", year, "/Y.rds")))
  x_rex <- rowSums(Z_rex) + rowSums(Y_rex)
  L_rex <- readRDS(file.path(rex3_path, paste0("REX3_", year, "/L.rds")))
  Z_b <- readRDS(file.path(output_path, paste0("Z_b_", year, ".rds")))
  L_forbio <- readRDS(file.path(forbio_path, paste0("L_", year, ".rds")))
  
  # make Leontief inverse of B quadrant (L_b)
  A_b <- t(t(Z_b) / x_rex)
  A_b[!is.finite(A_b)] <- 0
  A_b[A_b<0] <- 0
  saveRDS(A_b, file.path(output_path, paste0("A_b_", year, ".rds")))
  
  B <- 0-A_b
  L_b <- -L_forbio %*% B %*% L_rex
  saveRDS(L_b, file.path(output_path, paste0("L_b_", year, ".rds")))
  
  rm(L_forbio, L_b, L_rex, A_b, B); gc()
}
