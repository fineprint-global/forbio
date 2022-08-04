library(data.table)
library(tidyverse)

regions <- fread("inst/regions.csv")
regions <- regions[forbio==TRUE]
items <- fread("inst/products.csv")
items <- items[-c(10), ]
processes <- fread("inst/processes.csv")
nrreg <- nrow(regions[baci==TRUE])
nrcom <- nrow(items)
nrproc <- nrow(processes)


io_codes <- data.table(area_code = rep(regions[baci==TRUE, area_code], each = nrcom),
                       iso3c = rep(regions[baci==TRUE, iso3c], each = nrcom),
                       area = rep(regions[baci==TRUE, area], each = nrcom),
                       continent = rep(regions[baci==TRUE, continent], each = nrcom),
                       com_code = rep(items$com_code, nrreg),
                       item = rep(items$item, nrreg),
                       unit = rep(items$unit, nrreg))

su_codes <- data.table(area_code = rep(regions[baci==TRUE, area_code], each = nrproc),
                       area = rep(regions[baci==TRUE, area], each = nrproc),
                       continent = rep(regions[baci==TRUE, continent], each = nrproc),
                       proc_code = rep(processes$proc_code, nrreg),
                       process = rep(processes$process, nrreg))

fwrite(io_codes, file="/mnt/nfs_fineprint/tmp/forbio/io_codes.csv")
fwrite(su_codes, file="/mnt/nfs_fineprint/tmp/forbio/su_codes.csv")
fwrite(items, file="/mnt/nfs_fineprint/tmp/forbio/items.csv")
fwrite(processes, file="/mnt/nfs_fineprint/tmp/forbio/processes.csv")
fwrite(regions[baci==TRUE, .(area_code,area,iso3c,continent,baci_code)], file="/mnt/nfs_fineprint/tmp/forbio/regions.csv")