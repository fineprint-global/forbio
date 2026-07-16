
library("data.table")
library("tidyverse")
source("R/01_tidy_functions.R")

regions <- fread("inst/regions.csv")
regions <- regions[forbio==TRUE]
products <- fread("inst/items_fao.csv")


# MB SUP ---------------------------------------------------------------------------------------------------
cat("\nTidying material balances for supply tables.\n")

cat("\nStep 1: Tidying material balances of sawmill industry C (p04) and NC (p05).\n")

# Read files
sup_sawnwood <- fread("inst/mb_sawnwood_raw.csv")
sup_sawnwood <- sup_sawnwood[, `:=`(product = as.numeric(product), chips = as.numeric(chips), 
                                    sawdust = as.numeric(sawdust), shavings = as.numeric(shavings),
                                    shrinkage = as.numeric(shrinkage))]

# Aggregate and rename items
sup_sawnwood[,  `:=`(residues = na_sum(sup_sawnwood$sawdust, sup_sawnwood$shavings))]
sup_sawnwood[, `:=`(sawdust = NULL, shavings = NULL)]
sup_sawnwood <- sup_sawnwood[, c("area_code", "area", "proc_code", 
                                 "process", "product","chips","residues","shrinkage")]

# Apply continental average MB where no country-specific value available
sup_cont <- sup_sawnwood[is.na(area_code)]
sup_sawnwood <- merge(sup_sawnwood, regions[, .(area_code, continent)],
                      by = "area_code", all.x = TRUE)
sup_sawnwood <- merge(sup_sawnwood, sup_cont[, .(continent = area, proc_code, 
  c_product = product, c_chips = chips, c_residues = residues, c_shrinkage = shrinkage)],
  by = c("continent", "proc_code"), all.x = TRUE)

# Rescale continental average values to sum up to 100
sup_sawnwood[na_sum(c_product, c_chips, c_residues, c_shrinkage) != 100,
             `:=`(c_chips = c_chips/na_sum(c_product, c_chips, c_residues, c_shrinkage)*100, 
                  c_product = c_product/na_sum(c_product, c_chips, c_residues, c_shrinkage)*100, 
                  c_residues = c_residues/na_sum(c_product, c_chips, c_residues, c_shrinkage)*100, 
                  c_shrinkage = c_shrinkage/na_sum(c_product, c_chips, c_residues, c_shrinkage)*100)]

# Fill gaps with continental values
sup_sawnwood[!is.na(product) & is.na(na_sum(chips, residues, shrinkage)), 
    `:=`(chips = (100 - product) / na_sum(c_chips, c_residues, c_shrinkage) * c_chips,
         residues = (100 - product) / na_sum(c_chips, c_residues, c_shrinkage) * c_residues,
         shrinkage = (100 - product) / na_sum(c_chips, c_residues, c_shrinkage) * c_shrinkage)]

sup_sawnwood[!is.na(product) & is.na(na_sum(chips, residues)), 
             `:=`(chips = (100 - product - shrinkage) / na_sum(c_chips, c_residues) * c_chips,
                  residues = (100 - product - shrinkage) / na_sum(c_chips, c_residues) * c_residues)]

sup_sawnwood[is.na(product), 
    `:=`(product = c_product, chips = c_chips, residues = c_residues, shrinkage = c_shrinkage)]

sup_sawnwood[, `:=`(c_product = NULL, c_chips = NULL, c_residues = NULL, c_shrinkage = NULL)]

# Apply world average MB where no continental average available
sup_wrld <- sup_cont %>% 
  group_by(proc_code) %>% 
  summarize(w_product = mean(product, na.rm = TRUE),
            w_chips = mean(chips, na.rm = TRUE),
            w_residues = mean(residues, na.rm = TRUE),
            w_shrinkage = mean(shrinkage, na.rm = TRUE)) %>% 
  ungroup()
sup_sawnwood <- merge(sup_sawnwood, sup_wrld,
  by = c("proc_code"), all.x = TRUE)
sup_sawnwood[is.na(product), 
    `:=`(product = w_product, chips = w_chips, residues = w_residues, shrinkage = w_shrinkage)]
sup_sawnwood[, `:=`(w_product = NULL, w_chips = NULL, w_residues = NULL, w_shrinkage = NULL)]

# # Separate shrinkage which will be used later for cf_carbon
# sup_sawnwood[is.na(shrinkage), shrinkage := 100 - product - chips - residues]
# sup_sawnwood[shrinkage < 0, shrinkage := 0]

# Rescale final national values to sum up to 100
sup_sawnwood[na_sum(product, chips, residues, shrinkage) != 100,
             `:=`(chips = chips/na_sum(product, chips, residues, shrinkage)*100,  
                  product = product/na_sum(product, chips, residues, shrinkage)*100,
                  residues = residues/na_sum(product, chips, residues, shrinkage)*100,
                  shrinkage = shrinkage/na_sum(product, chips, residues, shrinkage)*100)]

# shrinkage_sawnwood <- sup_sawnwood[, c("area_code", "area", "proc_code","process","shrinkage")]

# Convert into percentages ignoring shrinkage losses
sup_sawnwood[, total := product + chips + residues]
sup_sawnwood[, `:=`(product = product / total,
           chips = chips / total,
           residues = residues / total,
           total = NULL, shrinkage = NULL)]
sup_sawnwood <- sup_sawnwood[!is.na(area_code)]
rm(sup_cont, sup_wrld)


cat("\nStep 2: Tidying material balances of veneer (p06) and plywood (p07) production.\n")

# Read files
sup_venply <- fread("inst/mb_veneer_plywood_raw.csv")
share_cnc <- fread("inst/share_cnc.csv")

share_venply <- share_cnc[com_code %in% c("c06","c07")]
setnames(share_venply,c("com_code","item"),c("proc_code","process"))
share_venply[proc_code == "c06", proc_code := "p06"]
share_venply[proc_code == "c07", proc_code := "p07"]

# Rename items 
setnames(sup_venply,c("chips,peeler_cores","sanding_dust"),c("chips","residues"))

# Prepare structure to calculate weighted average of MBs
sup_venply_average <- unique(sup_venply[, .(area_code, area, proc_code, process)])
sup_venply_average[, `:=` (product = NA, chips = NA, residues = NA, shrinkage = NA)]
sup_venply_average <- merge(sup_venply_average,
                     share_venply[, .(area_code, area, proc_code, c_share, nc_share)],
                     by = c("area_code", "area", "proc_code"),all.x = TRUE)
sup_c <- sup_venply[subproc_code %in% c("p06_c","p07_c")]
sup_c <- sup_c %>%
  rename(product_c = product, chips_c = chips, residues_c = residues, shrinkage_c = shrinkage)
sup_nc <- sup_venply[subproc_code %in% c("p06_nc","p07_nc")]
sup_nc <- sup_nc %>%
  rename(product_nc = product, chips_nc = chips, residues_nc = residues, shrinkage_nc = shrinkage)
sup_venply_average <- merge(sup_venply_average,
                            sup_c[, .(area_code, area, proc_code, process, product_c, chips_c, residues_c, shrinkage_c)],
                            by = c("area_code", "area", "proc_code", "process"),
                            all.x = TRUE)
sup_venply_average <- merge(sup_venply_average,
                            sup_nc[, .(area_code, area, proc_code, process, product_nc, chips_nc, residues_nc, shrinkage_nc)],
                            by = c("area_code", "area", "proc_code", "process"),
                            all.x = TRUE)

# Calculate (weighted - if info is available) averages
sup_venply <- sup_venply_average[, `:=`(product = (c_share * product_c + nc_share * product_nc) / 100,
                          chips = (c_share * chips_c + nc_share * chips_nc) / 100,
                          residues = (c_share * residues_c + nc_share * residues_nc) / 100,
                          shrinkage = (c_share * shrinkage_c + nc_share * shrinkage_nc) / 100)]
sup_venply[is.na(product), 
             `:=`(product = (product_c + product_nc)/2, chips = (chips_c + chips_nc)/2,
                  residues = (residues_c + residues_nc)/2, shrinkage = (shrinkage_c + shrinkage_nc)/2)]
sup_venply[is.na(product) & is.na(product_c), 
           `:=`(product = product_nc, chips = chips_nc, residues = residues_nc, shrinkage = shrinkage_nc)]
sup_venply[is.na(product) & is.na(product_nc), 
           `:=`(product = product_c, chips = chips_c, residues = residues_c, shrinkage = shrinkage_c)]
sup_venply[, `:=`(c_share = NULL, product_c = NULL, nc_share = NULL, product_nc = NULL, chips_c = NULL, chips_nc = NULL,
                  residues_c = NULL, residues_nc = NULL, shrinkage_c = NULL, shrinkage_nc = NULL)]
sup_venply <- sup_venply[order(sup_venply$area_code),]
rm(share_venply, share_cnc, sup_venply_average, sup_c, sup_nc)

# Recalculate continental average (due to new weighted countries' averages)
sup_venply <- merge(sup_venply, regions[, .(area_code, continent)],
                    by = "area_code",
                    all.x = TRUE)
sup_cont <- sup_venply %>%
  group_by(continent, proc_code, process) %>%
  summarize(product = mean(product, na.rm = TRUE),
            chips = mean(chips, na.rm = TRUE),
            residues = mean(residues, na.rm = TRUE),
            shrinkage = mean(shrinkage, na.rm = TRUE)) %>%
  ungroup()
setnames(sup_cont,c("continent"),c("area"))
setDT(sup_cont)
sup_cont <- sup_cont[!area=="ROW" & !is.na(area)]
sup_venply <- sup_venply[!is.na(area_code)]
sup_venply <- rbind(sup_venply, sup_cont, fill=TRUE)

# Apply continental average MB where no country-specific value available
sup_venply <- merge(sup_venply, sup_cont[, .(continent = area, proc_code, c_product = product, 
                                             c_chips = chips, c_residues = residues, c_shrinkage = shrinkage)],
                      by = c("continent", "proc_code"), all.x = TRUE)
sup_venply[!is.na(product) & is.na(na_sum(chips, residues, shrinkage)), 
             `:=`(chips = (100 - product) / na_sum(c_chips, c_residues, c_shrinkage) * c_chips,
                  residues = (100 - product) / na_sum(c_chips, c_residues, c_shrinkage) * c_residues,
                  shrinkage = (100 - product) / na_sum(c_chips, c_residues, c_shrinkage) * c_shrinkage)]
sup_venply[is.na(product), 
             `:=`(product = c_product, chips = c_chips, residues = c_residues, shrinkage = c_shrinkage)]
sup_venply[, `:=`(c_product = NULL, c_chips = NULL, c_residues = NULL, c_shrinkage = NULL)]

# Apply world average MB where no continental average available
sup_wrld <- sup_cont %>% 
  group_by(proc_code) %>% 
  summarize(w_product = mean(product, na.rm = TRUE),
            w_chips = mean(chips, na.rm = TRUE),
            w_residues = mean(residues, na.rm = TRUE),
            w_shrinkage = mean(shrinkage, na.rm = TRUE)) %>% 
  ungroup()
sup_venply <- merge(sup_venply, sup_wrld,
                      by = c("proc_code"), all.x = TRUE)
sup_venply[is.na(product), 
             `:=`(product = w_product, chips = w_chips, residues = w_residues, shrinkage = w_shrinkage)]
sup_venply[, `:=`(w_product = NULL, w_chips = NULL, w_residues = NULL, w_shrinkage = NULL)]

# Convert into percentages ignoring losses
sup_venply[, total := product + chips + residues]
sup_venply[, `:=`(product = product / total,
           chips = chips / total,
           residues = residues / total,
           total = NULL, shrinkage = NULL)]

# Save mb_sup_tidy
sup_venply <- sup_venply[!is.na(area_code)]
sup <- rbind(sup_sawnwood, sup_venply)
fwrite(sup, "inst/mb_sup_tidy.csv")

rm(sup_cont, sup_wrld, sup_sawnwood, sup_venply, sup)


# CF USE --------------------------------------------------------------------------------------------------------------------

cat("\nTidying forestry product conversion factors (CFs) for use tables calculation.\n")

# Read main file and select specific cf
cf_raw <- fread("inst/cf_raw.csv")
cf_raw <- merge(cf_raw, regions[, .(area_code, continent)], by = "area_code", all.x = TRUE)
# fill gaps
continental_cf <- cf_raw[area %in% continent, .(
  continent = area, com_code, item, subcom_code, subitem,
  source_code, source, unit, cf_type, description,
  cont_cf = cf)]

# Estimate continental averages
continental_cf_avg <- cf_raw[!is.na(continent), .(
  cf_avg = mean(cf, na.rm = TRUE),
  n_obs  = sum(!is.na(cf))
), by = .(continent, com_code, item, subcom_code, subitem, unit, cf_type)]
# Estimate global averages
global_cf_avg <- cf_raw[, .(
  cf_global = mean(cf, na.rm = TRUE)
), by = .(com_code, item, subcom_code, subitem, unit, cf_type)]
# Fill cf_avg ONLY where it is currently NA/NaN
continental_cf_avg[global_cf_avg,
                   cf_avg := fcoalesce(cf_avg, i.cf_global), 
                   on = .(com_code, item, subcom_code, subitem, unit, cf_type)]
# Join and update cf where it is currently NA
cf_raw <- cf_raw[!is.na(area_code)]
cf_raw[continental_cf_avg, 
       cf := fcoalesce(cf, i.cf_avg), 
       on = .(continent, com_code, item, subcom_code, subitem, unit, cf_type)]

cf_use_prep <- cf_raw[cf_type == "cf_use"]


cat("\nStep 1: Build weighted averages for c08 fibreboard.\n")

# derive fibreboard shares based on production data 
prod <- readRDS("input/fore_prod_tidy.rds")
subproducts <- fread("inst/subproducts.csv")
shares <- prod[item_code %in% c(products[com_code=="c08", fao_code], 
                                subproducts[com_code=="c08", item_code]) & 
                                  year %in% years] %>% 
  mutate(item = fifelse(item == "Medium/high density fibreboard (MDF/HDF)", "MDF/HDF", item)) %>% 
  # filter(year > 1996) %>% 
  select(area_code, area, item, year, production) %>% 
  spread(item, production) %>% 
  setDT()
# calculate global totals for RoW
row_shares <- shares %>% group_by(year) %>% 
  summarise(Fibreboard = sum(Fibreboard, na.rm = TRUE), 
            Hardboard = sum(Hardboard, na.rm = TRUE),
            `MDF/HDF` = sum(`MDF/HDF`, na.rm = TRUE),
            `Other fibreboard`= sum(`Other fibreboard`, na.rm = TRUE)) %>% 
  mutate(area_code = 999, area = "RoW")
shares <- rbind(shares, row_shares)
shares[, `:=`(Hardboard = Hardboard / Fibreboard,
  `MDF/HDF` = `MDF/HDF` / Fibreboard,
  `Other fibreboard` = `Other fibreboard` / Fibreboard,
  com_code = "c08", item = "Fibreboard")]
shares[is.na(shares)] <- 0

# Prepare structure to calculate weighted average of CFs
cf_average <- unique(cf_use_prep[com_code == "c08" & !is.na(area_code),
  .(area_code, area, com_code, item, unit, cf_type)])
cf_average[, cf := 0]
cf_average <- merge(cf_average,
  shares[, .(area_code, area, com_code, item, year, c08_1_share = Hardboard, 
  c08_2_share = `MDF/HDF`, c08_3_share = `Other fibreboard`)],
  by = c("area_code", "area", "com_code", "item"), all = TRUE)
cf_average <- cf_average %>% complete(year = min(cf_average$year, na.rm = T):max(cf_average$year, na.rm = T), 
  nesting(area_code, area, com_code, item, unit, cf_type), fill = list(cf = 0)) %>% as.data.table

cf_1 <- cf_use_prep[subcom_code == "c08_1"]
cf_1 <- cf_1 %>% rename(cf_1 = cf)
cf_2 <- cf_use_prep[subcom_code == "c08_2"]
cf_2 <- cf_2 %>% rename(cf_2 = cf)
cf_3 <- cf_use_prep[subcom_code == "c08_3"]
cf_3 <- cf_3 %>% rename(cf_3 = cf)

cf_average <- merge(cf_average,
  cf_1[, .(area_code, area, com_code, item, unit, cf_type, cf_1)],
  by = c("area_code", "area", "com_code", "item", "unit", "cf_type"),
  all.x = TRUE)
cf_average <- merge(cf_average,
  cf_2[, .(area_code, area, com_code, item, unit, cf_type, cf_2)],
  by = c("area_code", "area", "com_code", "item", "unit", "cf_type"),
  all.x = TRUE)
cf_average <- merge(cf_average,
  cf_3[, .(area_code, area, com_code, item, unit, cf_type, cf_3)],
  by = c("area_code", "area", "com_code", "item", "unit", "cf_type"),
  all.x = TRUE)

# apply continental average for CF where no country value available
cf_average[, continent := regions$continent[match(cf_average$area_code, regions$area_code)]]
cf_average[, `:=`(cf1c = mean(cf_1, na.rm = T), cf2c = mean(cf_2, na.rm = T), cf3c = mean(cf_3, na.rm = T)), by = continent]
cf_average[is.na(cf_1) | cf_1 == 0, cf_1 := cf1c]
cf_average[is.na(cf_2) | cf_2 == 0, cf_2 := cf2c]
cf_average[is.na(cf_3) | cf_3 == 0, cf_3 := cf3c]
# apply global average for CF where no country value available
cf_average[, `:=`(cf1c = mean(cf_1, na.rm = T), cf2c = mean(cf_2, na.rm = T), cf3c = mean(cf_3, na.rm = T))]
cf_average[is.na(cf_1) | cf_1 == 0, cf_1 := cf1c]
cf_average[is.na(cf_2) | cf_2 == 0, cf_2 := cf2c]
cf_average[is.na(cf_3) | cf_3 == 0, cf_3 := cf3c]
cf_average[, `:=`(cf1c = NULL, cf2c = NULL, cf3c = NULL)]

# apply continental average for shares where no country value available
cf_average[, `:=`(mean_s1 = mean(c08_1_share, na.rm=TRUE), 
                  mean_s2 = mean(c08_2_share, na.rm=TRUE), 
                  mean_s3 = mean(c08_3_share, na.rm=TRUE)), by = continent]
rowsums_means <- rowSums(cf_average[,.(mean_s1, mean_s2, mean_s3)])
cf_average[, `:=`(mean_s1 = mean_s1 / rowsums_means, mean_s2 = mean_s2 / rowsums_means, mean_s3 = mean_s3 / rowsums_means)]
cf_average[rowSums(cf_average[,.(c08_1_share, c08_2_share, c08_3_share)]) == 0, 
  `:=` (c08_1_share = mean_s1, c08_2_share = mean_s2, c08_3_share = mean_s3)]

# save fibreboard shares
fwrite(cf_average[, .(area_code, area, com_code, item, year, c08_1_share, c08_2_share, c08_3_share, cf_1, cf_2, cf_3)], "inst/share_fb_tidy.csv")

# Calculate weighted averages
cf_average[, `:=`(cf = (c08_1_share * cf_1 + c08_2_share * cf_2 + c08_3_share * cf_3), 
  literature = "Weighted average based on FAO, ITTO and United Nations (2020) and FAOSTAT (2022)")]

# Update cf_use_prep
cf_average <- cf_average[, .(area_code, area, com_code, item, unit, cf, cf_type, year, literature,
  description = NA, subcom_code = NA, subitem = NA, source = NA, source_code = NA)]
cf_use_prep[, year := NA]
cf_use_prep[, continent := NULL]
cf_use_prep <- rbind(cf_use_prep[com_code != "c08"], cf_average)

rm(shares, cf_1, cf_2, cf_3, cf_average, rowsums_means)


cat("\nStep 2: Build average CF for c11b mechanical and semi-chemical wood pulp.\n")
# derive mech. and semi-chem. pulp shares based on production data 
shares <- prod[item_code %in% c(products[com_code=="c11b", fao_code], 
  subproducts[com_code=="c11b", item_code])] %>% 
  # filter(year > 1996) %>% 
  select(area_code, area, item, year, production) %>% 
  distinct() %>% 
  spread(item, production) %>% 
  rename(mech = `Mechanical wood pulp (1961-2016)`, semi = `Semi-chemical wood pulp (1961-2016)`, total = `Mechanical and semi-chemical wood pulp`) %>% 
  as.data.table()
# calculate global totals for RoW
row_shares <- shares %>% group_by(year) %>%
  summarise(mech = sum(mech, na.rm = TRUE),
            semi = sum(semi, na.rm = TRUE),
            total = sum(total, na.rm = TRUE)) %>%
  mutate(area_code = 999, area = "RoW")
shares <- rbind(shares, row_shares)
# calculate shares
shares[, `:=`(mech = mech / (mech + semi), semi = semi / (mech + semi),
  com_code = "c11b", item = "Mechanical and semi-chemical wood pulp")]

# use 2016 shares for 2017ff (no data available)
shares[year > 2016, `:=`(mech = shares[year == 2016, mech][match(shares[year > 2016, area], shares[year == 2016, area])], 
  semi = shares[year == 2016, semi][match(shares[year > 2016, area], shares[year == 2016, area])])]

# use global average shares if no data available
shares <- merge(shares, shares[, .(mech_mean = mean(mech, na.rm=T), 
  semi_mean = mean(semi, na.rm=T)), by = year], all.x = TRUE, by = "year")
shares[is.na(mech), mech := mech_mean]
shares[is.na(semi), semi := semi_mean]
shares[, `:=`(mech_mean = NULL, semi_mean = NULL)]

# Prepare structure to calculate CFs
cf_average <- unique(cf_use_prep[!is.na(area_code) & com_code == "c11b",
  .(area_code, area, com_code, item, unit, cf_type)])
cf_average[, cf := 0]
cf_average <- merge(cf_average,
  shares[, .(area_code, area, com_code, item, year, mech, semi)],
  by = c("area_code", "area", "com_code", "item"), all = TRUE)
cf_average <- cf_average %>% complete(year = min(cf_average$year, na.rm = T):max(cf_average$year, na.rm = T), 
  nesting(area_code, area, com_code, item, unit, cf_type), fill = list(cf = 0)) %>% as.data.table
cf_average[, `:=`(unit = "m3sw/tonne", cf_type = "cf_use")]
cf_average <- cf_average[!is.na(year)]

cf_1 <- cf_raw[subcom_code == "c11b_1"]
cf_1 <- cf_1 %>% rename(cf_1 = cf)
cf_2 <- cf_raw[subcom_code == "c11b_2"]
cf_2 <- cf_2 %>% rename(cf_2 = cf)

cf_average <- merge(cf_average,
  cf_1[, .(area_code, area, com_code, item, unit, cf_type, cf_1)],
  by = c("area_code", "area", "com_code", "item", "unit", "cf_type"),
  all.x = TRUE)
cf_average <- merge(cf_average,
  cf_2[, .(area_code, area, com_code, item, unit, cf_type, cf_2)],
  by = c("area_code", "area", "com_code", "item", "unit", "cf_type"),
  all.x = TRUE)

# apply continental average where no country value available
cf_average[, continent := regions$continent[match(cf_average$area_code, regions$area_code)]]
cf_average[area == "Liechtenstein", continent := "EUR"]
cf_average[area == "Namibia", continent := "AFR"]
cf_average[area == "Botswana", continent := "AFR"]
cf_average[area == "Martinique", continent := "LAM"]
cf_average[area == "China, Taiwan Province of", continent := "ASI"]
cf_average[, `:=`(cf1_mean = mean(cf_1, na.rm = T), cf2_mean = mean(cf_2, na.rm = T)), by = c("continent", "year")]
cf_average[, `:=`(cf1_mean_glo = mean(cf_1, na.rm = T), cf2_mean_glo = mean(cf_2, na.rm = T)), by = "year"]
cf_average[is.na(cf_1), cf_1 := cf1_mean]
cf_average[is.na(cf_2), cf_2 := cf2_mean]
cf_average[is.na(cf_1), cf_1 := cf1_mean_glo]
cf_average[is.na(cf_2), cf_2 := cf2_mean_glo]

# Calculate weighted averages
cf_average[, `:=`(cf = (mech * cf_1 + semi * cf_2), 
  literature = "Weighted average based on FAO, ITTO and United Nations (2020) and FAOSTAT (2022)")]
cf_average <- cf_average[!is.na(cf), .(area_code, area, com_code, item, unit, cf, cf_type, year, literature,
  description = NA, subcom_code = NA, subitem = NA, source = NA, source_code = NA)]

# Update cf_use_prep
cf_use_prep <- rbind(cf_use_prep[com_code != "c11b"], cf_average)

rm(shares, cf_1, cf_2, cf_average)


cat("\nStep 3: Tidy the rest of cf_use_prep table.\n")

# Exclude CF of items that will not be used (c14) or that have already been tidied (c08, c11b)
cf_use_NA <- cf_use_prep[com_code %nin% c("c08", "c11b", "c14")]

# Apply continental average CF where no country-specific value available
cf_use_NA <- merge(cf_use_NA, regions[, .(area_code, continent)],
  by = "area_code", all.x = TRUE)
cf_use_NA[!is.na(continent), cfm := mean(cf, na.rm = T), by = c("com_code", "subcom_code", "continent")]
cf_use_NA[is.na(cf), cf := cfm]

# Apply world average CF where no continental average available
cf_use_NA[, cfm := mean(cf, na.rm = T), by = c("com_code", "subcom_code")]
cf_use_NA[is.na(cf), cf := cfm]
cf_use_NA[, `:=`(cfm = NULL, continent = NULL)]

# Update cf_use_prep
cf_use_prep <- rbind(cf_use_prep[com_code %in% c("c08", "c11b")], cf_use_NA)
rm(cf_use_NA)


cat("\nStep 5: Make final adjustments and write cf_use_tidy.\n")

# Give units consistent names
cf_use_prep[com_code == "c13", `:=`(unit = "tonne/tonne")]

# Add missing commodities
# Create CF for c10 osb as output of c01 industrial roundwood C and c02 industrial roundwood NC
cf_use_prep[com_code=="c10", `:=`(source = products$item[products$com_code=="c01"], source_code = "c01")]
cf_osb <- cf_use_prep[com_code=="c10"]
cf_osb[, `:=`(source = products$item[products$com_code=="c02"], source_code = "c02")]

# Create CF for items where CF equals 1
cf_missing <- unique(cf_raw[com_code %in% c("c01", "c02", "c03", "c17", "c18"),
  .(area_code, area, com_code, item)])
cf_missing[, `:=` (unit = "m3rw/m3p", cf = "1", cf_type = "cf_use")]


# Add CF for wood chips and residues, assuming residues to have only 85% of the density of wood chips
cf_chips <- fread("inst/cf_density_tidy.csv")[com_code=="c17", .(area_code, unit, cf)]
cf_chips <- merge(unique(cf_raw[com_code %in% c("c17", "c18"),
                                .(area_code, area, com_code, item)]),
                  cf_chips, by = c("area_code"), all.x = TRUE)
cf_chips[, `:=` (unit = "odmt/m3p", cf_type = "cf_use")]
cf_chips <- cf_chips[!is.na(area_code)]
cf_chips[com_code=="c18", cf := cf / 0.85]

# Create CFs for c19 from own assumption CF is 1.5 m3/tonne
cf_postconswood <- unique(cf_raw[com_code == "c15",
  .(area_code, area, com_code, item, unit, cf_type)])
cf_postconswood[, `:=` (cf = 1.5, com_code = "c19", item = products$item[products$com_code == "c19"], literature = "Own assumption")]

# Write final cf_use_tidy as csv
cf_use <- rbind(cf_use_prep, cf_osb, cf_missing, cf_postconswood, cf_chips, fill = TRUE)
cf_use <- cf_use[, `:=`(subitem = NULL, subcom_code = NULL)]
cf_use <- cf_use[is.na(literature), `:=` (literature = "Own assumption")]
cf_use <- unique(cf_use[order(cf_use$com_code, cf_use$area_code),])
cf_use_cont <- cf_use[is.na(area_code)]
cf_use_tidy <- cf_use[!is.na(area_code)]

fwrite(cf_use_tidy, "inst/cf_use_tidy.csv")
fwrite(cf_use_cont, "inst/cf_use_tidy_cont.csv")

rm(cf_missing, cf_osb, cf_postconswood, cf_use_prep, cf_use_cont, cf_use, cf_use_tidy)



# FEEDSTOCK ESTIMATE -------------------------------------------------------------

cat("\nTidy estimates for feedstock composition for pulp production.\n")

# Read file
pulp <- fread("inst/pulp_feedstock_raw.csv")

# Apply EUR continental average to EUR countries
pulp[, `:=`(continent = regions$continent[match(pulp$area_code, regions$area_code)])]
pulp[, `:=`(roundwood = if_else(!is.na(roundwood), roundwood, 
                                roundwood[match(paste(pulp$continent, pulp$proc_code), paste(pulp$area, pulp$proc_code))]),
            chips = if_else(!is.na(chips), chips, 
                            chips[match(paste(pulp$continent, pulp$proc_code), paste(pulp$area, pulp$proc_code))]))]
# Use global average for the others
pulp[, `:=`(roundwood = if_else(!is.na(roundwood), roundwood, mean(roundwood, na.rm = T)),
            chips = if_else(!is.na(chips), chips, mean(chips, na.rm = T))), by = "process"]

# Write file
fwrite(pulp, "inst/pulp_feedstock_tidy.csv")


cat("\nTidy recycled fibre content in c09 particle board.\n")

# Read and adapt file
wbp <- fread("inst/wbp_raw.csv")
wbp_recyc <- wbp[com_code == "c09", c("area_code", "area", "com_code","item", "recycled_fibre", "literature_recycledfibre")]
wbp_recyc <- wbp_recyc %>%
  rename(literature = literature_recycledfibre,
         proc_code = com_code,
         process = item)
wbp_recyc <- wbp_recyc[, `:=`(process = "Particle board production",
                              proc_code = "p09")]
fwrite(wbp_recyc, "inst/wbp_recyc_tidy.csv")
rm(wbp, wbp_recyc)
