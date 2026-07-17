library(data.table)
library(tidyverse)

regions <- fread("inst/regions.csv")
regions <- regions[forbio==TRUE]
regions <- regions[order(regions$area_code),]
items <- fread("inst/items.csv")[1:23]
processes <- fread("inst/processes.csv")[proc_code != "pxy"]
nrreg <- nrow(regions[forbio==TRUE])
nrcom <- nrow(items)
nrproc <- nrow(processes)


io_labels <- data.table(area_code = rep(regions[forbio==TRUE, area_code], each = nrcom),
                       iso3c = rep(regions[forbio==TRUE, iso3c], each = nrcom),
                       area = rep(regions[forbio==TRUE, area], each = nrcom),
                       continent = rep(regions[forbio==TRUE, continent], each = nrcom),
                       EU = rep(regions[forbio==TRUE, EU], each = 2),
                       com_code = rep(items$com_code, nrreg),
                       item = rep(items$item, nrreg),
                       unit = rep(items$unit, nrreg))

su_labels <- data.table(area_code = rep(regions[forbio==TRUE, area_code], each = nrproc),
                       iso3c = rep(regions[forbio==TRUE, iso3c], each = nrproc),
                       area = rep(regions[forbio==TRUE, area], each = nrproc),
                       continent = rep(regions[forbio==TRUE, continent], each = nrproc),
                       EU = rep(regions[forbio==TRUE, EU], each = 2),
                       proc_code = rep(processes$proc_code, nrreg),
                       process = rep(processes$process, nrreg))

# fd_labels <- data.table(area_code = rep(regions[forbio==TRUE, area_code], each = 3),
#                        iso3c = rep(regions[forbio==TRUE, iso3c], each = 3),
#                        area = rep(regions[forbio==TRUE, area], each = 3),
#                        continent = rep(regions[forbio==TRUE, continent], each = 3),
#                        EU = rep(regions[forbio==TRUE, EU], each = 2),
#                        fd = rep(c("material use", "energy use", "balancing"), nrreg))

fd_labels <- data.table(area_code = rep(regions[forbio==TRUE, area_code], each = 2),
                        iso3c = rep(regions[forbio==TRUE, iso3c], each = 2),
                        area = rep(regions[forbio==TRUE, area], each = 2),
                        continent = rep(regions[forbio==TRUE, continent], each = 2),
                        EU = rep(regions[forbio==TRUE, EU], each = 2),
                        fd = rep(c("material use", "energy use"), nrreg))

fwrite(io_labels, file="/mnt/nfs_fineprint/tmp/forbio/io_labels.csv")
fwrite(su_labels, file="/mnt/nfs_fineprint/tmp/forbio/su_labels.csv")
fwrite(fd_labels, file="/mnt/nfs_fineprint/tmp/forbio/fd_labels.csv")
fwrite(items, file="/mnt/nfs_fineprint/tmp/forbio/items.csv")
fwrite(processes, file="/mnt/nfs_fineprint/tmp/forbio/processes.csv")
fwrite(regions[, .(area_code,area,iso3c,continent,EU,baci_code)], file="/mnt/nfs_fineprint/tmp/forbio/regions.csv")
