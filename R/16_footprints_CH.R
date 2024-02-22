library(tidyverse)
library(data.table)
library(Matrix)


# Read data ---------------------------------------------------------------------
folder <- "/mnt/nfs_fineprint/tmp/forbio/"
io_codes <- fread(file=paste0(folder,"io_codes.csv"))
fd_codes <- fread(file=paste0(folder,"fd_codes.csv"))
regions <- fread(file=paste0(folder,"regions.csv"))
Y <- readRDS(paste0(folder,"Y.rds"))
E <- readRDS(paste0(folder,"E.rds"))

# settings
country <- "Switzerland"
iso <- regions$iso3c[regions$area==country]
years <- 1997:2017
# yr <- 2017
extensions <- c("roundwood", "secondary")
ext <- extensions[1] # either track flows of roundwood or of secondary wood inputs

# environmental extension
e <- io_codes
e[, roundwood := 1]
e[!com_code %in% c("c01","c02","c03"), roundwood := 0]
e[, secondary := 1]
e[!com_code %in% c("c12","c19"), secondary := 0]


# Run footprint calculations ----------------------------------------------------
for(yr in years){
  L <- readRDS(paste0("/mnt/nfs_fineprint/tmp/forbio/",yr,"_L.rds"))
  Yi <- Y[[as.character(yr)]]
  y <- rowSums(as.matrix(Yi)[, fd_codes$area==country])
  FP <- t(t(as.vector(as.matrix(e[, ..ext]))*L) * y)
  colnames(FP) <- rownames(FP) <- short_index <- paste0(io_codes$iso3c, "_", io_codes$item)
  FP <- as(FP, "TsparseMatrix")
  results <- data.table(origin = rownames(FP)[FP@i + 1], target = colnames(FP)[FP@j + 1], value = FP@x)
  results[,`:=`(iso_origin = str_sub(origin, 1, 3),
                item_origin = str_sub(origin, 5, 100),
                iso_final = str_sub(target, 1, 3),
                item_final = str_sub(target, 5, 100),
                consumer = country,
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
  
  fwrite(results, paste0("output/",iso,"/",iso,"_",ext,"_",yr,".csv"))
  cat(paste0("Calculations done for ", yr, "\n"))
}
