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
rex3_path <- file.path("/mnt/nfs_fineprint/tmp/rex")
forbio_path <- file.path("/mnt/nfs_fineprint/tmp/forbio")
output_path <- file.path("/mnt/nfs_fineprint/tmp/forbio/forbio-rex")

sup_file <- file.path(basic_input_path, "forbio-rex3_sup.csv")
use_file <- file.path(basic_input_path, "forbio-rex3_use.csv")
conc_file <- file.path(basic_input_path, "forbio_rex3_reg.csv")
y_rds_file <- file.path(forbio_path, paste0("Y.rds"))

# Load data
sup <- read.csv(sup_file)
use <- read.csv(use_file)
conc <- read.csv(conc_file)
conc$rex_code[is.na(conc$rex_code)] <- 190

as_matrix <- function(x) {
  y <- as.matrix(sapply(x[4:ncol(x)], as.numeric)) # Takes information from the 5th column to the last one, I guess the code, name, and total are excluded so only the data
  y_rowSums <- rowSums(y, na.rm = TRUE) # For every row in matrix y, it calculates the sum of that row while ignoring NA values
  if(!all(x[["Total"]] == y_rowSums)) stop() # This line checks if a column named "Total" in the input x matches the calculated row sums of the matrix y.
  y[is.na(y)] <- 0 # Any NA (Not Available or missing) values in the matrix y are replaced with zeros.
  dimnames(y) <- NULL # This removes the row and column names (if any) from the matrix y.
  Matrix(y)
}


Sup <- as_matrix(sup)
Use <- as_matrix(use)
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
    tmp <- Sup[1:nprod, ] %*% Tec[[i]] * Use[1:nprod, ]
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

years <- 1997:2017

year <- 2017

for(year in years){
  print(year)
  
  output_file <- file.path(output_path, paste0("B_quadrant_", year, ".rds"))
  z_rex3_rds_file <- file.path(rex3_path, paste0("REX3_", year, "/Z.rds"))
  y_rex3_rds_file <- file.path(rex3_path, paste0("REX3_", year, "/Y.rds"))
  
  Y_all <- readRDS(y_rds_file)
  Y_FORBIO <- Y_all[[as.character(year)]]
  colnames(Y_FORBIO) <- sub("_.*", "", colnames(Y_FORBIO))
  Y_FORBIO <- agg(Y_FORBIO)
  Z_rex <- readRDS(z_rex3_rds_file)
  
  B_quadrant <- hybridise(Sup, Use, Cou, Y_FORBIO, Z_rex)
  saveRDS(B_quadrant, output_file)
  
  rm(Y_all, Z_rex, B_quadrant)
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
  
  # File paths
  l_rex3_rds_file <- file.path(rex3_path, paste0("REX3_", year, "/L.rds"))
  b_quadrant_file <- file.path(output_path, paste0("B_quadrant_", year, ".rds"))
  b_inverse_file <- file.path(output_path, paste0("B_inverse_", year, ".rds"))
  l_forbio_file <- file.path(forbio_path, paste0("/", year, "_L.rds"))
  z_rex3_rds_file <- file.path(rex3_path, paste0("REX3_", year, "/Z.rds"))
  y_rex3_rds_file <- file.path(rex3_path, paste0("REX3_", year, "/Y.rds"))
  
  Z_rex <- readRDS(z_rex3_rds_file)
  Y_rex <- readRDS(y_rex3_rds_file)
  x_rex <- rowSums(Z_rex) + rowSums(Y_rex)
  
  D_inv <- readRDS(l_rex3_rds_file)
  
  B <- readRDS(b_quadrant_file)
  B <- t(t(B) / x_rex)
  B[!is.finite(B)] <- 0
  B[B<0] <- 0
  B <- 0-B
  
  A_inv <- readRDS(l_forbio_file)
  
  B_inv <- -A_inv %*% B %*% D_inv
  saveRDS(B_inv, b_inverse_file)
  
  rm(A_inv, B_inv, D_inv, B); gc()
}
