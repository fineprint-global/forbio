# Supply chain calculations with the linked FORBIO-REX model
library(Matrix)
library(data.table)

##  aggregate columns of a matrix by their name -------
agg <- function(x) { x <- as.matrix(x) %*% sapply(unique(colnames(x)),"==",colnames(x));  return(x) }


# File paths
basic_input_path <- file.path("inst/forbio-rex")
rex3_path <- file.path("/mnt/nfs_fineprint/tmp/rex/")
forbio_path <- file.path("/mnt/nfs_fineprint/tmp/forbio")
output_path <- file.path("/mnt/nfs_fineprint/tmp/forbio/forbio-rex")


# Read files from REX3 (rex) and FORBIO (for)
year <- 2017
L_b <- readRDS(file.path(output_path, paste0("L_b_", year, ".rds")))
Z_b <- readRDS(file.path(output_path, paste0("Z_b_", year, ".rds")))
Z_rex <- readRDS(file.path(rex3_path, paste0("REX3_", year, "/Z.rds")))
Y_rex <- readRDS(file.path(rex3_path, paste0("REX3_", year, "/Y.rds")))
L_rex <- readRDS(file.path(rex3_path, paste0("REX3_", year, "/L.rds")))
Y_for <- readRDS(file.path(forbio_path, paste0("Y_material_", year, ".rds")))
Y_for_hh <- readRDS(file.path(forbio_path, paste0("Y_hh_", year, ".rds")))
Y_for_e <- readRDS(file.path(forbio_path, paste0("Y_energy_", year, ".rds")))
Z_for <- readRDS(file.path(forbio_path, paste0("Z.rds")))[[as.character(year)]]
L_for <- readRDS(file.path(forbio_path, paste0("L_", year, ".rds")))
A_b <- t(t(Z_b) / (rowSums(Z_rex) + rowSums(Y_rex)))

# set indices
index_t <- c(18,49:53) + rep(rep(0:188)*163, each = 6)
index_o <- c(1:17,19:48,54:163) + rep(rep(0:188)*163, each = (163-6))


# calculate A_rex and L_rex_oo
A_rex <- t(t(Z_rex) / (rowSums(Z_rex) + rowSums(Y_rex)))
# A_for <- t(t(Z_for) / (rowSums(Z_for) + rowSums(Y_for)))
L_rex_oo <- solve(diag(length(index_o)) - A_rex[index_o,index_o])


# adapt Y_for to match REX column structure
conc <- read.csv(file.path(basic_input_path, "forbio_rex3_reg.csv"))
colnames(Y_for) <- conc$rex_code
Y_for <- Y_for[, !is.na(conc$rex_code)]
Y_for <- agg(Y_for)
# add missing columns and reorder to match REX regions classification
Y_for_full <- matrix(0, nrow = nrow(Y_for), ncol = length(as.character(1:189)))
colnames(Y_for_full) <- as.character(1:189)
existing_colnames <- intersect(as.character(1:189), colnames(Y_for))
Y_for_full[, existing_colnames] <- Y_for[, existing_colnames, drop = FALSE]



# Supply chain impact mapping ----------------- 
# directly consumed wood

# L_b %*% Y_rex
# R <- L_b[, index_t] %*% (Y_rex[index_t,] + A_rex[index_t,index_o] %*% L_rex_oo[index_o,index_o] %*% Y_rex[index_o,])
# R_oo <- L_forbio %*% (Y_forbio + A_b[, index_o] %*% L_rex_oo %*% Y_rex[index_o,])
R <- L_for %*% (Y_for_full + A_b %*% L_rex %*% Y_rex)
R_dir <- t(t(L_for) * rowSums(Y_for_full))
saveRDS(R, paste0("output/R_", year, ".rds"))
saveRDS(R_dir, paste0("output/R_dir_", year, ".rds"))


# Supply chain impact mapping ----------------- 
# indirectly consumed wood

# Link Production vs Target
# E_target_P_T_oo <- L_for %*% A_b[, index_o] %*% t(t(L_rex_oo[index_o, index_o]) * rowSums(Y_rex[index_o,]))
E_target_P_T <- L_for %*% A_b %*% t(t(L_rex) * rowSums(Y_rex))
saveRDS(E_target_P_T, paste0("output/E_target_P_T_", year, ".rds"))
# Link Production vs Final Supply
E_target_P_FS <- L_for %*% A_b %*% L_rex %*% diag(rowSums(Y_rex))
# Link Production vs Final Demand
E_target_P_FDreg <- L_for %*% A_b %*% L_rex %*% Y_rex
# Link Target vs Final Supply
E_target_T_FS <- L_for %*% A_b %*% L_rex %*% diag(rowSums(Y_rex))
# Link Target vs Final Demand
E_target_T_FDreg <- L_for %*% A_b %*% L_rex %*% Y_rex
# Link Final Supply vs Final Demand
E_target_FS_FDreg <- L_for %*% A_b %*% L_rex %*% Y_rex




# %% example on how to disaggregate 2D matrix to 4D matrix
# 
# % some index for data compilation later
# for 
# n = 1:189
# i = 1 + (n-1)*163;
# j = i + 162;
# index_matrix_P(n,:) = i:j; 
# % index for Production Perspective
# end
# 
# 
# % Link Target vs Final Supply -->disaggregate into sectors and regions
# for 
# c1 = 1:189
# for 
# c2 = 1:189
# E_target_Treg_Tsec_FSreg_FSsec(c1,:,c2,:) = E_target_T_FS(index_matrix_P(c1,:),index_matrix_P(c2,:));
# end
# end
# % example link Target sector and final supply sector
# E_target_Tsec_FSsec(:,:) = sum(sum(E_target_Treg_Tsec_FSreg_FSsec,1),3);
# 
# 
# 
#  = L_for %*% A_b[,index_o] %*% L_rex_oo[index_o,index_o] %*% 
#                               rowSums(Y_rex[index_o,])

