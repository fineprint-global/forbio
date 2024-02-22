library(tidyverse)
library(data.table)
library(Matrix)

agg <- function(x) { 
  x <- as.matrix(x) %*% sapply(unique(colnames(x)),"==",colnames(x))
  return(x) }


# Read data ---------------------------------------------------------------------
io_codes <- fread(file="/mnt/nfs_fineprint/tmp/forbio/io_codes.csv")
su_codes <- fread(file="/mnt/nfs_fineprint/tmp/forbio/su_codes.csv")
fd_codes <- fread(file="/mnt/nfs_fineprint/tmp/forbio/fd_codes.csv")
regions <- fread(file="/mnt/nfs_fineprint/tmp/forbio/regions.csv")
Z <- readRDS("/mnt/nfs_fineprint/tmp/forbio/Z.rds")
Y <- readRDS("/mnt/nfs_fineprint/tmp/forbio/Y.rds")
X <- readRDS("/mnt/nfs_fineprint/tmp/forbio/X.rds")
E <- readRDS("/mnt/nfs_fineprint/tmp/forbio/E.rds")
# sup_c <- readRDS("/mnt/nfs_fineprint/tmp/forbio/mr_sup_c.rds")
# sup <- readRDS("/mnt/nfs_fineprint/tmp/forbio/mr_sup.rds")
use <- readRDS("data/use_final.rds")
fbs <- readRDS("data/fbs_final.rds")
btd_final <- readRDS("data/btd_final.rds")
btd_final[, `:=`(item = io_codes[1:23, item][match(btd_final$com_code, io_codes[1:23, com_code])],
                 from_iso = regions$iso3c[match(btd_final$from_code, regions$area_code)],
                 to_iso = regions$iso3c[match(btd_final$to_code, regions$area_code)])]
btd <- readRDS("data/btd.rds")
# environmental extension
e <- io_codes
e[, roundwood := 1]
e[!com_code %in% c("c01","c02","c03"), roundwood := 0]
e[, secondary := 1]
e[!com_code %in% c("c12","c19"), secondary := 0]


# Set parameter ---------------------------------------------------------------------
# define country
area <- "Austria"
iso <- regions$iso3c[regions$area==area]

# define extension
extensions <- c("roundwood", "secondary")
ext <- extensions[1]

# define year
years <- 2015:2017
yr <- 2017



# various analyses ---------------------------------------------------------------------
# sup_c <- sup_c[[as.character(yr)]]
# sup <- sup[[as.character(yr)]]
# use <- use[year==yr & area=="Austria", ]
# fbs <- fbs[year %in% 2015:2017 & area=="Austria",]
# write_csv(fbs,"output/AUT/fbs.csv")
# 
# mr_use <- readRDS("/mnt/nfs_fineprint/tmp/forbio/mr_use.rds")
# mr_use <- mr_use[[as.character(yr)]]
# at_use <- as.matrix(mr_use[, su_codes$iso3c==iso])
# at_use_detailed <- cbind(io_codes, use = rowSums(at_use) + rowSums(Yi[, fd_codes$area==area]))
# # fwrite(at_use_detailed, "output/AUT/use_per_origin.csv")
# rownames(at_use) <- paste0(io_codes$com_code, "_", io_codes$item)
# at_use <- t(agg(t(at_use)))
# write.csv(at_use, "output/AUT/use.csv")
# 
# mr_sup <- readRDS("/mnt/nfs_fineprint/tmp/forbio/mr_sup.rds")
# mr_sup <- mr_sup[[as.character(yr)]]
# at_sup <- as.matrix(mr_sup[su_codes$iso3c==iso,])
# colnames(at_sup) <- paste0(io_codes$com_code, "_", io_codes$item)
# at_sup <- agg(at_sup)
# rownames(at_sup) <- colnames(at_use)
# write.csv(at_sup, "output/AUT/supply.csv")
# 
# # at_imports <- btd[year==yr & to_iso==iso]
# # at_exports <- btd[year==yr & from_iso==iso]
# at_imports <- btd[year==yr & to==area]
# at_imports <- merge(at_imports[,.(from_code,from,com_code,item,unit,year,FAO_value=value)], 
#                     at_use_detailed[use != 0,.(from_code=area_code,from=area,com_code,item,unit,year=2017,FORBIO_value=use)],
#                     by = c("from_code","from","com_code","item","unit","year"), all = TRUE)
# at_imports <- at_imports[from != area,]
# fwrite(at_imports, "output/AUT/imports.csv")
# # at_exports <- btd[year==yr & from==area]
# # fwrite(at_exports, "output/AUT/exports.csv")



# define RM function --------------------------------------------------------------
RM <- function(L_inverse=L, extension, data_vector, indicator) {
  FP <- t(t(extension*L_inverse) * data_vector)
  colnames(FP) <- rownames(FP) <- short_index <- paste0(io_codes$iso3c, "_", io_codes$item)
  FP <- as(FP, "TsparseMatrix")
  results <- data.table(origin = rownames(FP)[FP@i + 1], target = colnames(FP)[FP@j + 1], value = FP@x)
  results[,`:=`(iso_origin = str_sub(origin, 1, 3),
                item_origin = str_sub(origin, 5, 100),
                iso_final = str_sub(target, 1, 3),
                item_final = str_sub(target, 5, 100),
                country = area,
                year = yr,
                extension = ext,
                indicator = indicator,
                value = value)]
  
  # add auxiliary info on origin and target commodities
  results[,`:=`(continent_origin = io_codes$continent[match(results$iso_origin, io_codes$iso3c)],
                continent_final = io_codes$continent[match(results$iso_final, io_codes$iso3c)])]
  
  # reorder columns
  results <- results %>%
    mutate(value = round(value)) %>% 
    filter(value > 0) %>% 
    select(-origin, -target) %>% 
    relocate(c(country, year, continent_origin), .before = iso_origin) %>% 
    relocate(continent_final, .before = iso_final) %>% 
    relocate(value, .after = item_final)
  
  results
}

results <- data.table()

for(yr in years){
  
  L <- readRDS(paste0("/mnt/nfs_fineprint/tmp/forbio/",yr,"_L.rds"))
  Xi <- X[, as.character(yr)]
  Yi <- Y[[as.character(yr)]]
  Zi <- Z[[as.character(yr)]]
  
  # calculate RMX/RMM --------------------------------------------------------------
  exports <- cbind(Zi, Yi)
  exports[io_codes$area!=area,] <- 0
  exports <- rowSums(exports[, c(io_codes$area!=area, fd_codes$area!=area)])
  imports <- cbind(Zi, Yi)
  imports[io_codes$area==area,] <- 0
  imports <- rowSums(imports[, c(io_codes$area==area, fd_codes$area==area)])
  final_demand <- rowSums(Yi[, fd_codes$area==area])
  # input <- rowSums(Zi[,io_codes$area==area]) + rowSums(Yi[, fd_codes$area==area])
  
  for(ext in extensions){
    RMX <- RM(extension = as.vector(as.matrix(e[, ..ext])), data_vector = exports, indicator = "RMX")
    RMM <- RM(extension = as.vector(as.matrix(e[, ..ext])), data_vector = imports, indicator = "RMM")
    RMC <- RM(extension = as.vector(as.matrix(e[, ..ext])), data_vector = final_demand, indicator = "RMC")
    RMI <- rbind(RMC, RMX) %>% 
      group_by(country, year, continent_origin, iso_origin, item_origin, continent_final, iso_final, item_final) %>% 
      summarise(value = sum(value, na.rm = TRUE)) %>% 
      mutate(extension = ext, indicator = "RMI")
    results <- rbindlist(list(results,RMX,RMM,RMC,RMI))
  }
  
  cat(paste0("Calculations done for ", yr, "\n"))
  
}

# calculate average and write results
results <- results %>% 
  spread(year, value)
setDT(results)
results[, c("2015", "2016", "2017") := lapply(.SD, function(x) replace(x, is.na(x), 0)), .SDcols = c("2015", "2016", "2017")]
results[, value := rowMeans(.SD), .SDcols = c("2015", "2016", "2017")]
fwrite(results, paste0("output/",iso,"/results.csv"))
