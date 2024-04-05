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
# sup_c <- readRDS("/mnt/nfs_fineprint/tmp/forbio/mr_sup_c.rds")
# sup <- readRDS("/mnt/nfs_fineprint/tmp/forbio/mr_sup.rds")
# use <- readRDS("data/use_final.rds")
# fbs <- readRDS("data/fbs_final.rds")

# sup_c <- sup_c[[as.character(yr)]]
# sup <- sup[[as.character(yr)]]
# use <- use[year==yr & area=="Austria", ]
# fbs <- fbs[year %in% 2015:2017 & area=="Austria",]
# write_csv(fbs,"output/AUT/fbs.csv")
# 
# mr_use <- readRDS("/mnt/nfs_fineprint/tmp/forbio/mr_use.rds")
# mr_use <- mr_use[[as.character(yr)]]
# at_use <- as.matrix(mr_use[, su_codes$iso3c==iso])
# at_use_detailed <- cbind(io_codes, use = rowSums(at_use) + rowSums(Y[[as.character(yr)]][, fd_codes$area==area]))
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
# at_exports <- btd[year==yr & from==area]
# fwrite(at_exports, "output/AUT/exports.csv")


# comparison of import data ---------------------------------------------------------------------
btd_final <- readRDS("data/btd_final.rds")
btd_final[, `:=`(item = io_codes[1:23, item][match(btd_final$com_code, io_codes[1:23, com_code])],
                 from = regions$area[match(btd_final$from_code, regions$area_code)],
                 to = regions$area[match(btd_final$to_code, regions$area_code)])]
btd <- readRDS("data/btd.rds")
mr_use <- readRDS("/mnt/nfs_fineprint/tmp/forbio/mr_use.rds")

results <- data.table()
for(yr in years){
  at_btd <- btd[year==yr & to==area & round(value) != 0]
  at_btd_final <- btd_final[year==yr & from!=area & to==area & round(value) != 0]
  at_use <- as.matrix(mr_use[[as.character(yr)]][, su_codes$iso3c==iso])
  at_y <- Y[[as.character(yr)]][, fd_codes$area==area]
  at_use <- cbind(io_codes, use = rowSums(at_use) + rowSums(at_y))
  
  results <- rbindlist(list(results, 
                            at_btd[,.(from_code,from,com_code,item,year,source="FAO_btd",value=round(value))],
                            at_btd_final[,.(from_code,from,com_code,item,year,source="FORBIO_btd",value=round(value))],
                            at_use[round(use) != 0 & area != "Austria",
                                   .(from_code=area_code,from=area,com_code,item,year=yr,source="FORBIO_use",value=round(use))]))
}

# calculate average and write results
results <- results %>% 
  spread(year, value, fill = 0)
setDT(results)
results[, value := round(rowMeans(.SD),2), .SDcols = c("2015", "2016", "2017")]
fwrite(results, paste0("output/",iso,"/imports_all_years.csv"))

results <- results %>% 
  select(-"2015", -"2016", -"2017") %>% 
  spread(source, value, fill = 0)
fwrite(results, paste0("output/",iso,"/imports.csv"))



# comparison of export data ---------------------------------------------------------------------

results <- data.table()
for(yr in years){
  at_btd <- btd[year==yr & from==area & round(value) != 0]
  at_btd_final <- btd_final[year==yr & from==area & to!=area & round(value) != 0]
  
  at_exp <- as.matrix(mr_use[[as.character(yr)]][io_codes$iso3c==iso, su_codes$iso3c!=iso])
  rownames(at_exp) <- io_codes$com_code[io_codes$iso3c==iso]
  colnames(at_exp) <- su_codes$iso3c[su_codes$iso3c!=iso]
  at_exp <- agg(t(agg(at_exp)))
  at_exp <- data.table(iso3c = rownames(at_exp), at_exp)
  at_exp <- gather(at_exp, com_code, value, -iso3c)
  at_y <- Y[[as.character(yr)]][io_codes$iso3c==iso, fd_codes$area!=area]
  rownames(at_y) <- io_codes$com_code[io_codes$iso3c==iso]
  colnames(at_y) <- fd_codes$iso3c[fd_codes$iso3c!=iso]
  at_y <- agg(t(agg(at_y)))
  at_y <- data.table(iso3c = rownames(at_y), at_y)
  at_y <- gather(at_y, com_code, value, -iso3c)
  at_exp <- merge(io_codes, at_exp, all = TRUE)
  at_exp <- merge(at_exp, at_y, all = TRUE)
  at_exp[, `:=`(value.x = ifelse(is.na(value.x), 0, value.x),
                value.y = ifelse(is.na(value.y), 0, value.y))]
  at_exp[, value := value.x + value.y]
  
  results <- rbindlist(list(results, 
                            at_btd[,.(to_code,to,com_code,item,year,source="FAO_btd",value=round(value))],
                            at_btd_final[,.(to_code,to,com_code,item,year,source="FORBIO_btd",value=round(value))],
                            at_exp[round(value) != 0, .(to_code=area_code,to=area,com_code,item,year=yr,source="FORBIO_use",value=round(value))]))
}

# calculate average and write results
results <- results %>% 
  spread(year, value, fill = 0)
setDT(results)
results[, value := round(rowMeans(.SD),2), .SDcols = c("2015", "2016", "2017")]
fwrite(results, paste0("output/",iso,"/exports_all_years.csv"))

results <- results %>% 
  select(-"2015", -"2016", -"2017") %>% 
  spread(source, value, fill = 0)
fwrite(results, paste0("output/",iso,"/exports.csv"))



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
imports <- data.table()
exports <- data.table()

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
