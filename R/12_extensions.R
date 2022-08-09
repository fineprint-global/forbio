
library(data.table)
library(tidyverse)
source("R/01_tidy_functions.R")

# Read files
processes <- fread("inst/processes.csv")
cf_carbon <- fread("inst/cf_carbon_tidy.csv")
years <- 1997:2017
regions <- fread("inst/regions.csv")
regions <- regions[forbio==TRUE]


# Create environmental extensions "env_ext" table in carbon units -------------------------------------

sup_reported <- readRDS("data/sup_reported.rds")
# sup_bal <- readRDS("data/sup_bal.rds")
# sup <- readRDS("data/sup.rds")
sup_bal <- readRDS("data/sup_bal_final.rds")
sup <- readRDS("data/sup_final.rds")


# Create environmental extensions table
env_ext <- data.table(expand.grid(area_code = c(regions$area_code), year = years, 
                                  proc_code = unique(processes$proc_code)))
env_ext[, `:=`(area = regions$area[match(env_ext$area_code, regions$area_code)],
               process = processes$process[match(env_ext$proc_code, processes$proc_code)])]
origin <- data.table(expand.grid(origin = c("Nature", "Socioeconomy", "Overreported", "Unknown source"),
                                 proc_code = unique(processes$proc_code)))
env_ext <- merge(
  env_ext[, .(area_code, area, year, proc_code, process)],
  processes[, .(proc_code, process)],
  all = TRUE, allow.cartesian = TRUE)
env_ext <- merge(env_ext, origin, by = "proc_code", allow.cartesian = TRUE)
env_ext[, value := NA_real_]

# Aggregate overreported items supplied by pxy (in sup_reported)
overreported <- sup_reported[proc_code == "pxy"]
overreported <- merge(overreported, cf_carbon[, .(area_code, area, com_code, item, cf)],
                      by = c("area_code", "area", "com_code", "item"))
overreported[, `:=`(production = production * cf)]
overreported[, `:=`(cf = NULL)]
overreported <- overreported %>%
  group_by(proc_code, process, area_code, area, year) %>%
  summarize(production = na_sum(production))
overreported <- as.data.table(overreported)

# Allocate overreported flows in env_ext
env_ext <- merge(env_ext, overreported[, .(area_code, area, year, proc_code, process, production)], 
                 by = c("area_code", "area", "year", "proc_code", "process"),
                 all = T)
env_ext <- env_ext[origin == "Overreported", value := production]
env_ext[, `:=`(production = NULL)]

rm(overreported)

# # Aggregate gaps supplied by pxy (in sup_bal)
# gap <- sup_bal[proc_code == "pxy"]
# gap <- merge(gap, cf_carbon[, .(area_code, area, com_code, item, cf)],
#              by = c("area_code", "area", "com_code", "item"))
# gap[, `:=`(production = production * cf)]
# gap[, `:=`(cf = NULL)]
# gap <- gap %>%
#   group_by(area_code, area, year, proc_code, process) %>%
#   summarize(production = na_sum(production))
# gap <- as.data.table(gap)
# 
# # Allocate pxy from sup_bal to "Unknown source"
# env_ext <- merge(env_ext, gap[, .(area_code, area, year, proc_code, process, production)],
#                  by = c("area_code", "area", "year", "proc_code", "process"),
#                  all = T)
# env_ext <- env_ext[origin == "Unknown source", value := production]
# env_ext[, `:=`(production = NULL)]
# env_ext <- env_ext[!(year %nin% years), ]
# 
# rm(cf, cf_carbon, origin, gap, sup_bal_prod, shares, sup_structure)
# 
# 
# # Store results 
# 
# saveRDS(env_ext, "data/env_ext.rds")


# Allocate figures from use ------------------------------------------

# Allocate pxy (use gaps) to "Unknown source"
sup_bal <- sup_bal[proc_code == "pxy"]
gap <- merge(sup_bal, cf_carbon[, .(area_code, area, com_code, item, cf)],
             by = c("area_code", "area", "com_code", "item"))
gap[, `:=`(production = production * cf)]
gap[, `:=`(cf = NULL)]
gap <- gap %>%
  group_by(area_code, area, year, proc_code, process) %>%
  summarize(production = na_sum(production))
gap <- as.data.table(gap)

env_ext <- merge(env_ext, gap[, .(area_code, area, year, proc_code, process, production)],
                 by = c("area_code", "area", "year", "proc_code", "process"),
                 all = T)
env_ext <- env_ext[origin == "Unknown source", value := na_sum(value, production)]
env_ext[, `:=`(production = NULL)]


# Allocate primary processes to "Nature"
nat <- sup[proc_code %in% c("p01", "p02", "p03", "p11c")]
nat <- merge(nat, cf_carbon[, .(area_code, area, com_code, item, cf)],
             by = c("area_code", "area", "com_code", "item"))
nat[, `:=`(production = production * cf)]
nat[, `:=`(cf = NULL)]
nat <- nat %>%
  group_by(area_code, area, year, proc_code, process) %>%
  summarize(production = na_sum(production))
nat <- as.data.table(nat)

env_ext <- merge(env_ext, nat[, .(area_code, area, year, proc_code, process, production)],
                 by = c("area_code", "area",  "year", "proc_code", "process"),
                 all = T)
env_ext <- env_ext[origin == "Nature", value := production]
env_ext[, `:=`(production = NULL)]

# Allocate recovery processes (p12, p17) to "Socioeconomy"
socioeco <- sup[proc_code %in% c("p12", "p17")]
socioeco <- merge(socioeco, cf_carbon[, .(area_code, area, com_code, item, cf)],
                  by = c("area_code", "area", "com_code", "item"))
socioeco[, `:=`(production = production * cf)]
socioeco[, `:=`(cf = NULL)]
socioeco <- socioeco %>%
  group_by(area_code, area, year, proc_code, process) %>%
  summarize(production = na_sum(production))
socioeco <- as.data.table(socioeco)

env_ext <- merge(env_ext, socioeco[, .(area_code, area, year, proc_code, process, production)],
                 by = c("area_code", "area", "year", "proc_code", "process"),
                 all = T)
env_ext <- env_ext[origin == "Socioeconomy", value := production]
env_ext[, `:=`(production = NULL)]

env_ext[, value := round(value, 2)]
env_ext <- env_ext[year %in% years]

rm(cf_carbon, gap, nat, socioeco, sup, sup_bal, sup_reported)


# Store 

saveRDS(env_ext, "data/env_ext_final.rds")

saveRDS(env_ext, file="/mnt/nfs_fineprint/tmp/forbio/E.rds")
