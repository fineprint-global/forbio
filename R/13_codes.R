library(data.table)
library(tidyverse)

regions <- fread("inst/regions.csv")
regions <- regions[forbio==TRUE]
regions <- regions[order(regions$area_code),]
items <- fread("inst/products.csv")
items <- items[-c(10), ]
processes <- fread("inst/processes.csv")
nrreg <- nrow(regions[forbio==TRUE])
nrcom <- nrow(items)
nrproc <- nrow(processes)


io_codes <- data.table(area_code = rep(regions[forbio==TRUE, area_code], each = nrcom),
                       iso3c = rep(regions[forbio==TRUE, iso3c], each = nrcom),
                       area = rep(regions[forbio==TRUE, area], each = nrcom),
                       continent = rep(regions[forbio==TRUE, continent], each = nrcom),
                       com_code = rep(items$com_code, nrreg),
                       item = rep(items$item, nrreg),
                       unit = rep(items$unit, nrreg))

su_codes <- data.table(area_code = rep(regions[forbio==TRUE, area_code], each = nrproc),
                       iso3c = rep(regions[forbio==TRUE, iso3c], each = nrproc),
                       area = rep(regions[forbio==TRUE, area], each = nrproc),
                       continent = rep(regions[forbio==TRUE, continent], each = nrproc),
                       proc_code = rep(processes$proc_code, nrreg),
                       process = rep(processes$process, nrreg))

fd_codes <- data.table(area_code = rep(regions[forbio==TRUE, area_code], each = 2),
                       iso3c = rep(regions[forbio==TRUE, iso3c], each = 2),
                       area = rep(regions[forbio==TRUE, area], each = 2),
                       continent = rep(regions[forbio==TRUE, continent], each = 2),
                       fd = rep(c("energy use", "material use"), nrreg))

fwrite(io_codes, file="/mnt/nfs_fineprint/tmp/forbio/io_codes.csv")
fwrite(su_codes, file="/mnt/nfs_fineprint/tmp/forbio/su_codes.csv")
fwrite(fd_codes, file="/mnt/nfs_fineprint/tmp/forbio/fd_codes.csv")
fwrite(items, file="/mnt/nfs_fineprint/tmp/forbio/items.csv")
fwrite(processes, file="/mnt/nfs_fineprint/tmp/forbio/processes.csv")
fwrite(regions[, .(area_code,area,iso3c,continent,baci_code)], file="/mnt/nfs_fineprint/tmp/forbio/regions.csv")