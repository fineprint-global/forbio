library(tidyverse)
library(data.table)
library(Matrix)

agg <- function(x) { 
  x <- as.matrix(x) %*% sapply(unique(colnames(x)),"==",colnames(x))
  return(x) }


# Read data ---------------------------------------------------------------------
io_codes <- fread(file="/mnt/nfs_fineprint/tmp/forbio/io_labels.csv")
su_codes <- fread(file="/mnt/nfs_fineprint/tmp/forbio/su_labels.csv")
fd_codes <- fread(file="/mnt/nfs_fineprint/tmp/forbio/fd_labels.csv")
regions <- fread(file="/mnt/nfs_fineprint/tmp/forbio/regions.csv")
Z <- readRDS("/mnt/nfs_fineprint/tmp/forbio/Z.rds")
Y <- readRDS("/mnt/nfs_fineprint/tmp/forbio/Y.rds")
X <- readRDS("/mnt/nfs_fineprint/tmp/forbio/X.rds")
E <- readRDS("/mnt/nfs_fineprint/tmp/forbio/E.rds")

# define country
area <- "Austria"
iso <- regions$iso3c[regions$area==area]

# define extension
extensions <- c("roundwood", "secondary")
ext <- extensions[1]


# Run footprint calculations ----------------------------------------------------
yr <- 2017
for(yr in 1995:2023){
  L <- readRDS(paste0("/mnt/nfs_fineprint/tmp/forbio/L_",yr,".rds"))
  Xi <- X[, as.character(yr)]
  Yi <- Y[[as.character(yr)]]
  Zi <- Z[[as.character(yr)]]
  
  # environmental extension
  e <- io_codes
  e[, roundwood := 1]
  e[!com_code %in% c("c01","c02","c03"), roundwood := 0]
  e[, secondary := 1]
  e[!com_code %in% c("c12","c19"), secondary := 0]
  
  
  # calculate RMC --------------------------------------------------------------
  y <- rowSums(as.matrix(Yi)[, fd_codes$area==area])
  FP <- t(t(as.vector(as.matrix(e[, ..ext]))*L) * y)
  colnames(FP) <- rownames(FP) <- short_index <- paste0(io_codes$iso3c, "_", io_codes$item)
  FP <- as(FP, "TsparseMatrix")
  results <- data.table(origin = rownames(FP)[FP@i + 1], target = colnames(FP)[FP@j + 1], value = FP@x)
  results[,`:=`(iso_origin = str_sub(origin, 1, 3),
                item_origin = str_sub(origin, 5, 100),
                iso_final = str_sub(target, 1, 3),
                item_final = str_sub(target, 5, 100),
                consumer = area,
                year = yr,
                value = value)]
  
  # add auxiliary info on origin and target commodities
  results[,`:=`(continent_origin = io_codes$continent[match(results$iso_origin, io_codes$iso3c)],
                continent_final = io_codes$continent[match(results$iso_final, io_codes$iso3c)])]
  
  # reorder columns
  results <- results %>%
    mutate(value = round(value)) %>% 
    filter(value > 0) %>% 
    select(-origin, -target) %>% 
    relocate(c(consumer, year, continent_origin), .before = iso_origin) %>% 
    relocate(continent_final, .before = iso_final) %>% 
    relocate(value, .after = item_final)
  
  fwrite(results, paste0("output/",iso,"/",ext,"/",iso,"_RMC_",ext,"_",yr,".csv"))
  
  
  # calculate RMI --------------------------------------------------------------
  input <- rowSums(as.matrix(Zi)[,io_codes$area==area]) + rowSums(as.matrix(Yi)[, fd_codes$area==area])
  FP <- t(t(as.vector(as.matrix(e[, ..ext]))*L) * input)
  colnames(FP) <- rownames(FP) <- short_index <- paste0(io_codes$iso3c, "_", io_codes$item)
  FP <- as(FP, "dgTMatrix")
  results <- data.table(origin = rownames(FP)[FP@i + 1], target = colnames(FP)[FP@j + 1], value = FP@x)
  results[,`:=`(iso_origin = str_sub(origin, 1, 3),
                item_origin = str_sub(origin, 5, 100),
                iso_final = str_sub(target, 1, 3),
                item_final = str_sub(target, 5, 100),
                consumer = area,
                year = yr,
                value = value)]
  
  # add auxiliary info on origin and target commodities
  results[,`:=`(continent_origin = io_codes$continent[match(results$iso_origin, io_codes$iso3c)],
                continent_final = io_codes$continent[match(results$iso_final, io_codes$iso3c)])]
  
  # reorder columns
  results <- results %>%
    mutate(value = round(value)) %>% 
    filter(value > 0) %>% 
    select(-origin, -target) %>% 
    relocate(c(consumer, year, continent_origin), .before = iso_origin) %>% 
    relocate(continent_final, .before = iso_final) %>% 
    relocate(value, .after = item_final)
  
  fwrite(results, paste0("output/",iso,"/",ext,"/",iso,"_RMI_",ext,"_",yr,".csv"))
  
  cat(paste0("Calculations done for ", yr, "\n"))
  
}
