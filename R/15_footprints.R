library(tidyverse)
library(data.table)
library(Matrix)

agg <- function(x) { 
  x <- as.matrix(x) %*% sapply(unique(colnames(x)),"==",colnames(x))
  return(x) }

# Test footprint calculations ---------------------------------------------------------------------

io_codes <- fread(file="/mnt/nfs_fineprint/tmp/forbio/io_codes.csv")
su_codes <- fread(file="/mnt/nfs_fineprint/tmp/forbio/su_codes.csv")
fd_codes <- fread(file="/mnt/nfs_fineprint/tmp/forbio/fd_codes.csv")
Y <- readRDS("/mnt/nfs_fineprint/tmp/forbio/Y.rds")
X <- readRDS("/mnt/nfs_fineprint/tmp/forbio/X.rds")
E <- readRDS("/mnt/nfs_fineprint/tmp/forbio/E.rds")

yr <- 2017
L <- readRDS(paste0("/mnt/nfs_fineprint/tmp/forbio/",yr,"_L.rds"))
Xi <- X[, as.character(yr)]
Yi <- Y[[as.character(yr)]]

# area <- "all"
area <- "Austria"

if(area == "all"){
  y <- as.matrix(Yi)
  colnames(y) <- fd_codes$area
  y <- agg(y)
} else {
  y <- rowSums(as.matrix(Yi)[, fd_codes$area==area])
}

# environmental extension
# e <- E[year == yr & origin == "Nature" & proc_code %in% c("p01","p02","p03")]
# e[, com_code := paste0("c", str_sub(proc_code, 2, 3))]
# e <- merge(io_codes, e[, .(area_code, com_code, value)], by = c("area_code", "com_code"), all.x = TRUE)
# e[is.na(value), value := 0]
e <- io_codes
# e[, roundwood := X[,as.character(yr)]]
e[, roundwood := 1]
e[!com_code %in% c("c01","c02","c03"), roundwood := 0]

FP <- t(t(e$roundwood*L) * y)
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

fwrite(results, paste0("output/AUT/AUT_",yr,".csv"))
