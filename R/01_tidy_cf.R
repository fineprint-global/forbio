
library("data.table")
library("tidyverse")
source("R/01_tidy_functions.R")

regions <- fread("inst/regions.csv")
regions <- regions[forbio==TRUE]
products <- fread("inst/products.csv")
products <- products[-c(10), ]


# MB SUP ---------------------------------------------------------------------------------------------------
cat("\nTidying material balances for supply tables.\n")

cat("\nStep 1: Tidying material balances of sawnwood C (p04) and NC (p05) production.\n")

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
sup_venply <- fread("inst/mb_veneer,plywood_raw.csv")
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

# # Write shrinkage csv
# shrinkage_venply <- sup_venply[, c("area_code", "area", "proc_code","process","shrinkage")]
# shrinkage <- rbind(shrinkage_sawnwood, shrinkage_venply)
# fwrite(shrinkage, "inst/shrinkage_tidy.csv")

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
cf_use_prep <- cf_raw[cf_type == "cf_use"]


cat("\nStep 1: Build weighted averages for c08 fibreboard.\n")

# Read file
share_fb <- fread("inst/share_fb.csv")

# Prepare structure to calculate weighted average of CFs
cf_average <- unique(cf_use_prep[com_code == "c08",
                               .(area_code, area, com_code, item, unit, cf_type)])
cf_average[, `:=` (cf = NA)]
cf_average <- cf_average[, `:=`(cf = as.numeric(cf))]
cf_average <- merge(cf_average,
                     share_fb[, .(area_code, area, com_code, item, c08_1_share, c08_2_share, c08_3_share)],
                     by = c("area_code", "area", "com_code", "item"),all.x = TRUE)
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

# Calculate (weighted - if info is available) averages
cf_average[, `:=`(cf = (c08_1_share * cf_1 + c08_2_share * cf_2 + c08_3_share * cf_3)
                   / (c08_1_share + c08_2_share + c08_3_share), 
                  literature = "Weighted average based on FAO, ITTO and United Nations (2020) and FAOSTAT (2022)")]
cf_average[is.na(c08_1_share) & is.na(c08_2_share) & is.na(c08_3_share) & 
              !is.na(cf_1) & !is.na(cf_2) & !is.na(cf_3),
            `:=`(cf = (cf_1 + cf_2 + cf_3)/3, literature = "Average based on FAO, ITTO and United Nations (2020)")]
cf_average[is.na(c08_1_share) & is.na(c08_2_share) & is.na(c08_3_share) &
             !is.na(cf_1) & !is.na(cf_2), `:=`(cf = (cf_1 + cf_2)/2,
                                               literature = "Average based on FAO, ITTO and United Nations (2020)")]
cf_average[is.na (cf) & !is.na(c08_1_share) & !is.na(c08_2_share) & !is.na(c08_3_share) & is.na(cf_1),
            `:=`(cf = (c08_2_share * cf_2 + c08_3_share * cf_3)/(c08_2_share + c08_3_share),
                 literature = "Weighted average based on FAO, ITTO and United Nations (2020) and FAOSTAT (2022)")]
cf_average[is.na (cf) & !is.na(c08_1_share) & !is.na(c08_2_share) & !is.na(c08_3_share) & is.na(cf_2),
            `:=`(cf = (c08_1_share * cf_1 + c08_3_share * cf_3)/(c08_1_share + c08_3_share),
                 literature = "Weighted average based on FAO, ITTO and United Nations (2020) and FAOSTAT (2022)")]
cf_average[is.na (cf) & !is.na(c08_1_share) & !is.na(c08_2_share) & !is.na(c08_3_share) & is.na(cf_3),
            `:=`(cf = (c08_1_share * cf_1 + c08_2_share * cf_2)/(c08_1_share + c08_2_share),
                 literature = "Weighted average based on FAO, ITTO and United Nations (2020) and FAOSTAT (2022)")]
cf_average[is.na(cf) & is.na(cf_2) & is.na(cf_3), `:=`(cf = cf_1, literature = "FAO, ITTO and United Nations (2020)")]
cf_average[is.na(cf) & is.na(cf_1) & is.na(cf_3), `:=`(cf = cf_2, literature = "FAO, ITTO and United Nations (2020)")]
cf_average[is.na(cf) & is.na(cf_1) & is.na(cf_2), `:=`(cf = cf_3, literature = "FAO, ITTO and United Nations (2020)")]

cf_average[, `:=`(c08_1_share = NULL, c08_2_share = NULL, c08_3_share = NULL, cf_1 = NULL, cf_2 = NULL, cf_3 = NULL)]
rm(share_fb, cf_1, cf_2, cf_3)

# Recalculate CF continental averages and apply where no country-specific value available
cf_average <- merge(cf_average, regions[, .(area_code, continent)],
                     by = "area_code",
                     all.x = TRUE)
cf_cont <- cf_average %>%
  group_by(continent, com_code, item, cf_type, unit) %>%
  summarize(cf = mean(cf, na.rm = TRUE)) %>%
  ungroup()
setnames(cf_cont,c("continent"),c("area"))
setDT(cf_cont)
cf_cont <- cf_cont[!area=="ROW" & !is.na(area)]
cf_average <- cf_average[!is.na(area_code)]
cf_average <- rbind(cf_average, cf_cont, fill=TRUE)
cf_average <- merge(cf_average, cf_cont[, .(continent = area, com_code, cf_type, c_cf = cf)],
                     by = c("continent", "com_code", "cf_type"), all.x = TRUE)
cf_average[is.na(cf), `:=`(cf = c_cf, literature = "Continental average based on FAO, ITTO and United Nations (2020)")]
cf_average[is.na(literature), `:=`(literature = "Continental average based on FAO, ITTO and United Nations (2020)")]
cf_average[, `:=`(c_cf = NULL)]

# Apply world average CF where no continental average available
cf_wrld <- cf_cont %>% 
  group_by(com_code, cf_type) %>% 
  summarize(w_cf = mean(cf, na.rm = TRUE)) %>% 
  ungroup()
cf_average <- merge(cf_average, cf_wrld,
                     by = c("com_code", "cf_type"), all.x = TRUE)
cf_average[is.na(cf), `:=`(cf = w_cf, literature = "World average based on FAO, ITTO and United Nations (2020)")]
cf_average[, `:=`(w_cf = NULL, continent = NULL)]
rm(cf_cont, cf_wrld)

# Update cf_use_prep
cf_average <- cf_average[, `:=`(description = NA, subcom_code = NA, subitem = NA, source = NA, source_code = NA)]
cf_use_prep <- cf_use_prep[com_code !="c08"]
cf_use_prep <- rbind(cf_use_prep, cf_average)

rm(cf_average)


cat("\nStep 2: Build average CF for c11b mechanical and semi-chemical wood pulp.\n")

# Prepare structure to calculate average of CFs (not weighted because irrelevant difference)
cf_average <- unique(cf_use_prep[com_code == "c11b",
                               .(area_code, area, com_code, item, unit, cf_type)])
cf_average[, `:=` (cf = NA)]
cf_average <- cf_average[, `:=`(cf = as.numeric(cf))]
cf_1 <- cf_use_prep[subcom_code == "c11b_1"]
cf_1 <- cf_1 %>% rename(cf_1 = cf)
cf_2 <- cf_use_prep[subcom_code == "c11b_2"]
cf_2 <- cf_2 %>% rename(cf_2 = cf)

cf_average <- merge(cf_average,
                     cf_1[, .(area_code, area, com_code, item, unit, cf_type, cf_1)],
                     by = c("area_code", "area", "com_code", "item", "unit", "cf_type"),
                     all.x = TRUE)
cf_average <- merge(cf_average,
                     cf_2[, .(area_code, area, com_code, item, unit, cf_type, cf_2)],
                     by = c("area_code", "area", "com_code", "item", "unit", "cf_type"),
                     all.x = TRUE)
rm(cf_1, cf_2)

# Calculate average or use available CF
cf_average[!is.na(cf_1) & !is.na(cf_2), `:=`(cf = na_sum(cf_1, cf_2) / 2,
                                             literature = "Average based on FAO, ITTO and United Nations (2020)")]
cf_average[!is.na(cf_1) & is.na(cf_2), `:=`(cf = cf_1,
                                            literature = "FAO, ITTO and United Nations (2020)")]
cf_average[, `:=`(cf_1 = NULL, cf_2 = NULL)]

# Recalculate CF continental averages and apply where no country-specific value available
cf_average <- merge(cf_average, regions[, .(area_code, continent)],
                     by = "area_code",
                     all.x = TRUE)
cf_cont <- cf_average %>%
  group_by(continent, com_code, item, cf_type, unit) %>%
  summarize(cf = mean(cf, na.rm = TRUE)) %>%
  ungroup()
setnames(cf_cont,c("continent"),c("area"))
setDT(cf_cont)
cf_cont <- cf_cont[!area=="ROW" & !is.na(area)]
cf_average <- cf_average[!is.na(area_code)]
cf_average <- rbind(cf_average, cf_cont, fill=TRUE)
cf_average <- merge(cf_average, cf_cont[, .(continent = area, com_code, cf_type, c_cf = cf)],
                     by = c("continent", "com_code", "cf_type"), all.x = TRUE)
cf_average[is.na(cf), `:=`(cf = c_cf, literature = "Continental average based on FAO, ITTO and United Natios (2020)")]
cf_average[is.na(literature) & is.na(area_code), `:=`(literature = "Continental average based on FAO, ITTO and United Natios (2020)")]
cf_average[, `:=`(c_cf = NULL)]

# Apply world average cf where no continental average available
cf_wrld <- cf_cont %>% 
  group_by(com_code, cf_type) %>% 
  summarize(w_cf = mean(cf, na.rm = TRUE)) %>% 
  ungroup()
cf_average <- merge(cf_average, cf_wrld,
                     by = c("com_code", "cf_type"), all.x = TRUE)
cf_average[is.na(cf), `:=`(cf = w_cf, literature = "World average based on FAO, ITTO and United Natios (2020)")]
cf_average[, `:=`(w_cf = NULL, continent = NULL)]
rm(cf_cont, cf_wrld)

# Update cf_use_prep
cf_average <- cf_average[, `:=`(description = NA, subcom_code = NA, subitem = NA, 
                                  source = NA, source_code = NA)]
cf_use_prep <-cf_use_prep[com_code !="c11b"]
cf_use_prep <- rbind(cf_use_prep, cf_average)

rm(cf_average)


cat("\nStep 3: Tidy the rest of cf_use_prep table.\n")

# Exclude CF of item that will not be used (c14) or that have already been tidied (c08, c11b)
cf_use_prep <- cf_use_prep[!com_code == "c14"]
cf_use_NA <- cf_use_prep[com_code %nin% c("c08", "c11b", "c14")]

# Calculate continental average CF and apply where no country-specific value available
cf_use_NA <- merge(cf_use_NA, regions[, .(area_code, continent)],
                     by = "area_code",
                     all.x = TRUE)
cf_cont <- cf_use_NA %>%
  group_by(continent, com_code, item, cf_type, subcom_code, unit) %>%
  summarize(cf = mean(cf, na.rm = TRUE)) %>%
  ungroup()
setnames(cf_cont,c("continent"),c("area"))
setDT(cf_cont)
cf_cont <- cf_cont[!area=="ROW" & !is.na(area)]

cf_use_NA <- merge(cf_use_NA, cf_cont[, .(continent = area, com_code, cf_type, c_cf = cf, subcom_code)],
                     by = c("continent", "com_code", "cf_type", "subcom_code"), all.x = TRUE)
cf_use_NA[is.na(cf), `:=`(cf = c_cf, literature = "Continental average based on FAO, ITTO and United Nations (2020)")]
cf_use_NA[, `:=`(c_cf = NULL)]

# Apply world average CF where no continental average available
cf_wrld <- cf_cont %>%
  group_by(com_code, cf_type, subcom_code) %>%
  summarize(w_cf = mean(cf, na.rm = TRUE)) %>%
  ungroup()
cf_use_NA <- merge(cf_use_NA, cf_wrld,
                     by = c("com_code", "cf_type", "subcom_code"), all.x = TRUE)
cf_use_NA[is.na(cf), `:=`(cf = w_cf, literature = "World average based on FAO, ITTO and United Nations (2020)")]
cf_use_NA[, `:=`(w_cf = NULL, continent = NULL)]
rm(cf_cont, cf_wrld)

# Update cf_use_prep
cf_use_prep <- cf_use_prep[com_code %in% c("c08", "c11b")]
cf_use_prep <- rbind(cf_use_prep, cf_use_NA)
rm(cf_use_NA)


cat("\nStep 5: Last final adjustments and write cf_use_tidy .\n")

# Give units consistent names
cf_use_prep <- cf_use_prep[com_code %in% c("c17", "c18"), `:=`(unit = "m3p/m3sw")]
cf_use_prep <- cf_use_prep[com_code == "c13", `:=`(unit = "tonne/tonne")]

# Adding missing commodities
# Create CF for c10 osb as output of c01 industrial roundwood coniferous and c02 industrial roundwood non-coniferous
cf_use_prep[com_code=="c10", `:=`(source = products$item[products$com_code=="c01"], source_code = "c01")]
cf_osb <- cf_use_prep[com_code=="c10"]
cf_osb[, `:=`(source = products$item[products$com_code=="c02"], source_code = "c02")]

# Create CF for items where CF equals 1
cf_missing <- unique(cf_raw[com_code %in% c("c01", "c02", "c03"),
                              .(area_code, area, com_code, item)])
cf_missing[, `:=` (unit = "m3rw/m3p", cf = "1", cf_type = "cf_use")]

# Create CFs for c19 from assumption CF is 1.5 m3sw/tonne
cf_postconswood <- unique(cf_raw[com_code == "c15",
                                 .(area_code, area, com_code, item, unit, cf_type)])
cf_postconswood[, `:=` (cf = 1.5)]
cf_postconswood <- cf_postconswood[, `:=`(cf = as.numeric(cf))]
cf_postconswood[, `:=` (com_code = "c19", item = products$item[products$com_code == "c19"])]
cf_postconswood <- cf_postconswood[, `:=` (literature = "Own assumption")]

# Write final cf_use_tidy as csv
cf_use <- rbind(cf_use_prep, cf_osb, cf_missing, cf_postconswood, fill = TRUE)
cf_use <- cf_use[, `:=`(subitem = NULL, subcom_code = NULL)]
cf_use <- cf_use[is.na(literature), `:=` (literature = "Own assumption")]
cf_use <- cf_use[order(cf_use$com_code, cf_use$area_code),]
cf_use_cont <- cf_use[is.na(area_code)]
cf_use_tidy <- cf_use[!is.na(area_code)]

fwrite(cf_use_tidy, "inst/cf_use_tidy.csv")
fwrite(cf_use_cont, "inst/cf_use_tidy_cont.csv")

rm(cf_missing, cf_osb, cf_postconswood, cf_use_prep, cf_use_cont, cf_use, cf_use_tidy)


# CF CARBON -------------------------------------------------------------------------------------------------------------

cat("\nBuild CF carbon based on cf_pdensity, cf_wdensity and cf_shipping_weight.\n")

# Read basis file and select needed CFs
cf_raw <- fread("inst/cf_raw.csv")
cf_carbon_prep <- cf_raw[cf_type != "cf_use"]
cf_carbon_prep[, `:=`(source_code= NULL, source = NULL)]

# Set NAs for blank values in literature column
cf_carbon_prep$literature[cf_carbon_prep$literature == ""] <- NA


cat("\nStep 1: Fill out missing values for subitems of c01 industrial roundwood, coniferous and c02 non-coniferous.\n")

# Select items
cf_carbon_rw <- cf_carbon_prep[com_code %in% c("c01", "c02")]

# Build continental averages CF and apply where no country-specific value available
cf_carbon_rw  <- merge(cf_carbon_rw , regions[, .(area_code, continent)],
                       by = "area_code", all.x = TRUE)
cf_cont <- cf_carbon_rw %>%
  group_by(continent, com_code, subcom_code, item, subitem, cf_type, description, unit) %>%
  summarize(cf = mean(cf, na.rm = TRUE)) %>%
  ungroup()
setnames(cf_cont,c("continent"),c("area"))
setDT(cf_cont)
cf_cont <- cf_cont[!area=='ROW' & !is.na(area)]
cf_carbon_rw <- cf_carbon_rw[!is.na(area_code)]
cf_carbon_rw <- rbind(cf_carbon_rw, cf_cont, fill=TRUE)

cf_carbon_rw <- merge(cf_carbon_rw, cf_cont[, .(continent = area, com_code, subcom_code, cf_type, c_cf = cf)],
                    by = c("continent", "com_code", "subcom_code", "cf_type"), all.x = TRUE)
cf_carbon_rw[is.na(cf), `:=`(cf = c_cf, literature = "Continental average based on FAO, ITTO and United Nations (2020)")]
cf_carbon_rw[, `:=`(c_cf = NULL)]

# Apply world average CF where no continental average available
cf_wrld <- cf_cont %>% 
  group_by(com_code, subcom_code, cf_type) %>% 
  summarize(w_cf = mean(cf, na.rm = TRUE)) %>% 
  ungroup()
cf_carbon_rw <- merge(cf_carbon_rw, cf_wrld,
                    by = c("com_code", "subcom_code", "cf_type"), all.x = TRUE)
cf_carbon_rw[is.na(cf), `:=`(cf = w_cf, literature = "World average based on FAO, ITTO and United Nations (2020)")]
cf_carbon_rw[, `:=`(w_cf = NULL, continent = NULL)]
rm(cf_cont, cf_wrld)

# Update cf_carbon_prep
cf_carbon_prep <- cf_carbon_prep[com_code %nin% c("c01","c02")]
cf_carbon_rw <- cf_carbon_rw[is.na(literature), `:=`(literature = "Continental average based on FAO, ITTO and United Nations (2020)")]
cf_carbon_prep <- rbind(cf_carbon_prep, cf_carbon_rw, fill = TRUE)
rm(cf_carbon_rw)


cat("\nStep 2: Build (weighted) averages for c01 ind. roundwood coniferous and c02 non-coniferous.\n")

# Read file, first for c01 coniferous
share_irwc <- fread("inst/share_irwc.csv")

# Prepare structure to calculate weighted average CF
cf_average <- unique(cf_carbon_prep[com_code == "c01",
                                    .(area_code, area, com_code, item, unit, cf_type, description)])
cf_average[, `:=` (cf = NA, literature = NA)]
cf_average <- cf_average[, `:=`(cf = as.numeric(cf), literature = as.character(literature))]
cf_average <- merge(cf_average,
                    share_irwc[, .(area_code, area, com_code, item, c01_1_share, c01_2_share)],
                    by = c("area_code", "area", "com_code", "item"),all.x = TRUE)
cf_1 <- cf_carbon_prep[subcom_code == "c01_1"]
cf_1 <- cf_1 %>% rename(cf_1 = cf)
cf_2 <- cf_carbon_prep[subcom_code == "c01_2"]
cf_2 <- cf_2 %>% rename(cf_2 = cf)
cf_average <- merge(cf_average,
                    cf_1[, .(area_code, area, com_code, item, unit, cf_type, cf_1)],
                    by = c("area_code", "area", "com_code", "item", "unit", "cf_type"),
                    all.x = TRUE)
cf_average <- merge(cf_average,
                    cf_2[, .(area_code, area, com_code, item, unit, cf_type, cf_2)],
                    by = c("area_code", "area", "com_code", "item", "unit", "cf_type"),
                    all.x = TRUE)

# Calculate (weighted - if info available) average CF
cf_average[!is.na(cf_1) & !is.na(cf_2)
           , `:=`(cf = ((c01_1_share * cf_1 + c01_2_share * cf_2) / 100),
           literature = "Weighted average based on FAO, ITTO and United Nations (2020) and FAOSTAT (2022)")]
cf_average[is.na(c01_1_share) & is.na(c01_2_share) & !is.na(cf_1) & !is.na(cf_2),
           `:=`(cf = (cf_1 + cf_2)/2, literature = "Average based on FAO, ITTO and United Nations (2020)")]
cf_average[c01_1_share == "0" & c01_2_share == "0" & !is.na(cf_1) & !is.na(cf_2),
           `:=`(cf = (cf_1 + cf_2)/2, literature = "Average based on FAO, ITTO and United Nations (2020)")]
cf_average[is.na(cf) & is.na(cf_1), `:=`(cf = cf_2, literature = "Based on FAO, ITTO and United Nations (2020)")]
cf_average[is.na(cf) & is.na(cf_2), `:=`(cf = cf_1, literature = "Based on FAO, ITTO and United Nations (2020)")]
cf_average[, `:=`(c01_1_share = NULL, c01_2_share = NULL, cf_1 = NULL, cf_2 = NULL)]
rm(share_irwc, cf_1, cf_2)

# Update cf_carbon_prep
cf_carbon_prep <- rbind(cf_carbon_prep, cf_average, fill = TRUE)
rm(cf_average)

# Now read file for c02 ind. roundwood non-coniferous and prepare structure
share_irwnc <- fread("inst/share_irwnc.csv")
cf_average <- unique(cf_carbon_prep[com_code == "c02",
                                    .(area_code, area, com_code, item, unit, cf_type, description)])
cf_average[, `:=` (cf = NA, literature = NA)]
cf_average <- cf_average[, `:=`(cf = as.numeric(cf), literature = as.character(literature))]
cf_average <- merge(cf_average,
                    share_irwnc[, .(area_code, area, com_code, item, c02_1_share, c02_2_share)],
                    by = c("area_code", "area", "com_code", "item"), all.x = TRUE)
cf_1 <- cf_carbon_prep[subcom_code == "c02_1"]
cf_1 <- cf_1 %>% rename(cf_1 = cf)
cf_2 <- cf_carbon_prep[subcom_code == "c02_2"]
cf_2 <- cf_2 %>% rename(cf_2 = cf)
cf_average <- merge(cf_average,
                    cf_1[, .(area_code, area, com_code, item, unit, cf_type, cf_1)],
                    by = c("area_code", "area", "com_code", "item", "unit", "cf_type"),
                    all.x = TRUE)
cf_average <- merge(cf_average,
                    cf_2[, .(area_code, area, com_code, item, unit, cf_type, cf_2)],
                    by = c("area_code", "area", "com_code", "item", "unit", "cf_type"),
                    all.x = TRUE)

# Calculate (weighted - if info available) averages CFs
cf_average[!is.na(cf_1) & !is.na(cf_2)
           , `:=`(cf = ((c02_1_share * cf_1 + c02_2_share * cf_2) / (c02_1_share + c02_2_share)), 
                  literature = "Weighted average based on FAO, ITTO and United Nations (2020) and FAOSTAT (2022)")]
cf_average[c02_1_share==0 & c02_2_share==0 & !is.na(cf_1) & !is.na(cf_2),
           `:=`(cf = (cf_1 + cf_2)/2,
                literature = "Average based on FAO, ITTO and United Nations (2020)")]
cf_average[is.na(c02_1_share) & is.na(c02_2_share) & !is.na(cf_1) & !is.na(cf_2),
           `:=`(cf = (cf_1 + cf_2)/2,
                literature = "Average based on FAO, ITTO and United Nations (2020)")]
cf_average[is.na(cf_1), `:=`(cf = cf_2, literature = "Based on FAO, ITTO and United Nations (2020)")]
cf_average[is.na(cf_2), `:=`(cf = cf_1, literature = "Based on FAO, ITTO and United Nations (2020)")]
cf_average[, `:=`(c02_1_share = NULL, c02_2_share = NULL, cf_1 = NULL, cf_2 = NULL)]
rm(share_irwnc, cf_1, cf_2)

# Update cf_carbon_prep
cf_carbon_prep <- rbind(cf_carbon_prep, cf_average, fill = TRUE)
rm(cf_average)


cat("\nStep 2: Build weighted averages wood density CF for c03 wood fuel.\n")

# Read file
share_cnc <- fread("inst/share_cnc.csv")
share_cnc <- share_cnc[com_code=='c03']

# Remove outlier (Malaysia and ASIA, wood fuel nc density too high)
cf_carbon_prep[area %in% c("Malaysia", "ASI") & com_code=="c03" & subcom_code=="c03_nc" & cf_type=="cf_wdensity",
               `:=`(cf = NA, literature = NA)]

# Prepare structure to calculate weighted average CFs
cf_average <- unique(cf_carbon_prep[com_code=='c03' & cf_type =='cf_wdensity',
                              .(area_code, area, com_code, item, unit, cf_type, description)])
cf_average[, `:=` (cf = NA, literature = NA)]
cf_average[, `:=`(cf = as.numeric(cf), literature = as.character(literature))]
cf_average <- merge(cf_average,
                     share_cnc[, .(area_code, area, com_code, item, c_share, nc_share)],
                     by = c("area_code", "area", "com_code", "item"),all.x = TRUE)
cf_c <- cf_carbon_prep[subcom_code=="c03_c"]
cf_c <- cf_c %>% rename(cf_c = cf)
cf_nc <- cf_carbon_prep[subcom_code=="c03_nc"]
cf_nc <- cf_nc %>% rename(cf_nc = cf)
cf_average <- merge(cf_average,
                     cf_c[, .(area_code, area, com_code, item, unit, cf_type, cf_c)],
                     by = c("area_code", "area", "com_code", "item", "unit", "cf_type"),
                     all.x = TRUE)
cf_average <- merge(cf_average,
                     cf_nc[, .(area_code, area, com_code, item, unit, cf_type, cf_nc)],
                     by = c("area_code", "area", "com_code", "item", "unit", "cf_type"),
                     all.x = TRUE)

# Include CFs from c01 and c02 for missing CF density of c03
cf_c01 <- cf_carbon_prep[com_code=="c01" & is.na(subcom_code)]
cf_c01 <- cf_c01 %>% rename(cf_c01 = cf)
cf_c02 <- cf_carbon_prep[com_code=="c02" & is.na(subcom_code)]
cf_c02 <- cf_c02 %>% rename(cf_c02 = cf)
cf_average <- merge(cf_average, cf_c01[, .(area, cf_c01)], by = c("area"), all.x = TRUE)
cf_average <- merge(cf_average, cf_c02[, .(area, cf_c02)], by = c("area"), all.x = TRUE)
rm(cf_c, cf_nc, cf_c01, cf_c02, share_cnc)

# Calculate (weighted - if info available) average CFs
cf_average[!is.na(c_share) & !is.na(nc_share) & !is.na(cf_c) & !is.na(cf_nc),
           `:=`(cf = (c_share * cf_c + nc_share * cf_nc) / 100, 
           literature = "Weighted average based on FAO, ITTO and United Nations (2020) and FAOSTAT (2022)")]
cf_average[!is.na(c_share) & !is.na(nc_share) & is.na(cf_c) & is.na(cf_nc),
           `:=`(cf = (c_share * cf_c01 + nc_share * cf_c02) / 100, 
                literature = "Weighted average of c01 and c02, based on FAO, ITTO and United Nations (2020) and FAOSTAT (2022)")]
cf_average[is.na(c_share) & is.na(nc_share) & !is.na(cf_nc) & !is.na(cf_c),
            `:=`(cf = (cf_nc + cf_c)/2, 
                 literature = "Average based on FAO, ITTO and United Nations (2020)")]
cf_average[c_share==0 & nc_share==0 & is.na(cf_nc) & is.na(cf_c),
           `:=`(cf = (cf_c01 + cf_c02)/2, 
                literature = "Average of c01 and c02, based on FAO, ITTO and United Nations (2020)")]
cf_average[is.na(c_share) & is.na(nc_share) & is.na(cf_nc) & is.na(cf_c),
           `:=`(cf = (cf_c01 + cf_c02)/2, 
                literature = "Average of c01 and c02, based on FAO, ITTO and United Nations (2020)")]
cf_average[is.na(cf_nc) & !is.na(cf_c) & !is.na(nc_share) & !is.na(c_share),
           `:=`(cf = (c_share * cf_c + nc_share * cf_c02) / 100,
           literature = "Weighted average incl. c02, based on FAO, ITTO and United Nations (2020) and FAOSTAT (2022)")]
cf_average[, `:=`(c_share = NULL, nc_share = NULL, cf_c = NULL, cf_nc = NULL, cf_c01 = NULL, cf_c02 = NULL)]

# Update cf_carbon_prep
cf_carbon_prep <- cf_carbon_prep[!(com_code=="c03" & cf_type=="cf_wdensity")]
cf_carbon_prep <- rbind(cf_carbon_prep, cf_average, fill = TRUE)
rm(cf_average)


cat("\nStep 3: Build weighted average shipping weight CFs for c03 wood fuel, c06 veneer sheets and c07 plywood.\n")

# Read file
share_cnc <- fread("inst/share_cnc.csv")

# Prepare structure to calculate weighted average CFs
cf_average <- unique(cf_carbon_prep[com_code %in% c("c03", "c06", "c07") & cf_type=="cf_shipping_weight",
                                    .(area_code, area, com_code, item, unit, description, cf_type)])
cf_average[, `:=` (cf = NA, literature = NA)]
cf_average[, `:=` (cf = as.numeric(cf), literature = as.character(literature))]
cf_average <- merge(cf_average,
                    share_cnc[, .(area_code, area, com_code, item, c_share, nc_share)],
                    by = c("area_code", "area", "com_code", "item"),all.x = TRUE)
cf_c <- cf_carbon_prep[subcom_code %in% c("c03_c","c06_c","c07_c")]
cf_c <- cf_c %>% rename(cf_c = cf)
cf_nc <- cf_carbon_prep[subcom_code %in% c("c03_c","c06_nc","c07_nc")]
cf_nc <- cf_nc %>% rename(cf_nc = cf)

cf_average <- merge(cf_average,
                    cf_c[, .(area_code, area, com_code, item, unit, cf_type, cf_c)],
                    by = c("area_code", "area", "com_code", "item", "unit", "cf_type"),
                    all.x = TRUE)
cf_average <- merge(cf_average,
                    cf_nc[, .(area_code, area, com_code, item, unit, cf_type, cf_nc)],
                    by = c("area_code", "area", "com_code", "item", "unit", "cf_type"),
                    all.x = TRUE)

# Calculate (weighted - if info is available) average CFs
cf_average[!is.na(c_share) & !is.na(nc_share) & !is.na(cf_c) & !is.na(cf_nc) ,
           `:=`(cf = (c_share * cf_c + nc_share * cf_nc) / 100,
                  literature = "Weighted average based on FAO, ITTO and United Nations (2020) and FAOSTAT (2022)")]
cf_average[is.na(c_share) & !is.na(nc_share) & is.na(cf_c) & !is.na(cf_nc) ,
           `:=`(cf = cf_nc,
                literature = "Weighted average based on FAO, ITTO and United Nations (2020) and FAOSTAT (2022)")]
cf_average[is.na(c_share) & is.na(nc_share) & !is.na(cf_nc) & !is.na(cf_c),
           `:=`(cf = (cf_nc + cf_c)/2, literature = "Average based on FAO, ITTO and United Nations (2020)")]
cf_average[!is.na(c_share) & !is.na(nc_share) & !is.na(cf_c) & is.na(cf_nc),
           `:=`(cf = cf_c, literature = "Based on FAO, ITTO and United Nations (2020)")]
cf_average[!is.na(c_share) & !is.na(nc_share) & is.na(cf_c) & !is.na(cf_nc),
           `:=`(cf = cf_nc, literature = "Based on FAO, ITTO and United Nations (2020)")]
cf_average[is.na(c_share) & is.na(nc_share) & !is.na(cf_c) & is.na(cf_nc),
           `:=`(cf = cf_c, literature = "Based on FAO, ITTO and United Nations (2020)")]
cf_average[, `:=`(c_share = NULL, nc_share = NULL, cf_c = NULL, cf_nc = NULL)]
rm(share_cnc, cf_c, cf_nc)

# Recalculate continental average (due to new weighted countries' averages) CFs
cf_average <- merge(cf_average, regions[, .(area_code, continent)],
                    by = "area_code",
                    all.x = TRUE)
cf_cont <- cf_average %>%
  group_by(continent, com_code, item, cf_type, unit) %>%
  summarize(cf = mean(cf, na.rm = TRUE)) %>%
  ungroup()
setnames(cf_cont,c("continent"),c("area"))
setDT(cf_cont)
cf_cont <- cf_cont[!area=='ROW' & !is.na(area)]
cf_average <- cf_average[!is.na(area_code)]
cf_average <- rbind(cf_average, cf_cont, fill=TRUE)

# Apply continental average CF where no country-specific value available
cf_average <- merge(cf_average, cf_cont[, .(continent = area, com_code, cf_type, c_cf = cf)],
                    by = c("continent", "com_code", "cf_type"), all.x = TRUE)
cf_average[is.na(cf), `:=`(cf = c_cf, literature = "Continental average based on FAO, ITTO and United Nations (2020)")]
cf_average[, `:=`(c_cf = NULL)]

# Apply world average CF where no continental average available
cf_wrld <- cf_cont %>% 
  group_by(com_code, cf_type) %>% 
  summarize(w_cf = mean(cf, na.rm = TRUE)) %>% 
  ungroup()
cf_average <- merge(cf_average, cf_wrld,
                    by = c("com_code", "cf_type"), all.x = TRUE)
cf_average[is.na(cf), `:=`(cf = w_cf, literature = "World average based on FAO, ITTO and United Nations (2020)")]
cf_average[, `:=`(w_cf = NULL, continent = NULL)]
rm(cf_cont, cf_wrld)

# Update cf_carbon_prep
cf_average <- cf_average[is.na(literature), `:=`(literature = "Continental average based on FAO, ITTO and United Nations (2020)")]
cf_average <- cf_average[is.na(description) & com_code=='c03', `:=`(description = "typical shipping weight")]
cf_average <- cf_average[is.na(description) & com_code %in% c("c06", "c07"), `:=`(description = "average panel shipping weight")]
cf_carbon_prep <- cf_carbon_prep[!(com_code %in% c("c03", "c06", "c07") & cf_type=="cf_shipping_weight")]
cf_carbon_prep <- rbind(cf_carbon_prep, cf_average, fill = TRUE)
rm(cf_average, cf_raw)


cat("\nStep 4: Build weighted average CFs for c08 fibreboard.\n")

# Read file
share_fb <- fread("inst/share_fb.csv")

# Prepare structure to calculate weighted average CFs
cf_average <- unique(cf_carbon_prep[com_code == "c08",
                                   .(area_code, area, com_code, item, unit, description, cf_type)])
cf_average[, `:=` (cf = NA, literature = NA)]
cf_average <- cf_average[, `:=`(cf = as.numeric(cf), literature = as.character(literature))]
cf_average <- merge(cf_average,
                     share_fb[, .(area_code, area, com_code, item,
                                  c08_1_share, c08_2_share, c08_3_share)],
                     by = c("area_code", "area", "com_code", "item"),all.x = TRUE)
cf_1 <- cf_carbon_prep[subcom_code == "c08_1"]
cf_1 <- cf_1 %>% rename(cf_1 = cf)
cf_2 <- cf_carbon_prep[subcom_code == "c08_2"]
cf_2 <- cf_2 %>% rename(cf_2 = cf)
cf_3 <- cf_carbon_prep[subcom_code == "c08_3"]
cf_3 <- cf_3 %>% rename(cf_3 = cf)
cf_average <- merge(cf_average, cf_1[, .(area_code, area, com_code, item, unit, cf_type, cf_1)],
                     by = c("area_code", "area", "com_code", "item", "unit", "cf_type"), all.x = TRUE)
cf_average <- merge(cf_average, cf_2[, .(area_code, area, com_code, item, unit, cf_type, cf_2)],
                     by = c("area_code", "area", "com_code", "item", "unit", "cf_type"), all.x = TRUE)
cf_average <- merge(cf_average, cf_3[, .(area_code, area, com_code, item, unit, cf_type, cf_3)],
                     by = c("area_code", "area", "com_code", "item", "unit", "cf_type"), all.x = TRUE)
rm(cf_1, cf_2, cf_3)

# Calculate (weighted - if info available) average CFs
cf_average[, `:=`(cf = (c08_1_share * cf_1 + c08_2_share * cf_2 + c08_3_share * cf_3)
                   / (c08_1_share + c08_2_share + c08_3_share))]
cf_average[is.na(cf) & !is.na(c08_1_share) & !is.na(c08_2_share) & !is.na(c08_3_share) & is.na(cf_1),
           `:=`(cf = (c08_2_share * cf_2 + c08_3_share * cf_3)/(c08_2_share + c08_3_share))]
cf_average[is.na(cf) & !is.na(c08_1_share) & !is.na(c08_2_share) & !is.na(c08_3_share) & is.na(cf_2),
           `:=`(cf = (c08_1_share * cf_1 + c08_3_share * cf_3)/(c08_1_share + c08_3_share))]
cf_average[is.na(cf) & !is.na(c08_1_share) & !is.na(c08_2_share) & !is.na(c08_3_share) & is.na(cf_3),
           `:=`(cf = (c08_1_share * cf_1 + c08_2_share * cf_2)/(c08_1_share + c08_2_share))]
cf_average[!is.na(cf), `:=`(literature = "Weighted average based on FAO, ITTO and United Nations (2020) and FAOSTAT (2022)")]
cf_average[is.na(c08_1_share) & is.na(c08_2_share) & is.na(c08_3_share) & 
              !is.na(cf_1) & !is.na(cf_2) & !is.na(cf_3),
            `:=`(cf = (cf_1 + cf_2 + cf_3)/3, literature = "Average based on FAO, ITTO and United Nations (2020)")]
cf_average[is.na(c08_1_share) & is.na(c08_2_share) & is.na(c08_3_share) &
              !is.na(cf_1) & !is.na(cf_2),
            `:=`(cf = (cf_1 + cf_2)/2, literature = "Average based on FAO, ITTO and United Nations (2020)")]
cf_average[is.na(cf) & is.na(cf_2) & is.na(cf_3) & !is.na(cf_1),
           `:=`(cf = cf_1, literature = "Based on FAO, ITTO and United Nations (2020)")]
cf_average[is.na(cf) & is.na(cf_1) & is.na(cf_3) & !is.na(cf_2),
           `:=`(cf = cf_2, literature = "Based on FAO, ITTO and United Nations (2020)")]
cf_average[is.na(cf) & is.na(cf_1) & is.na(cf_2) & !is.na(cf_3),
           `:=`(cf = cf_3, literature = "Based on FAO, ITTO and United Nations (2020)")]

# Leave out outlier China since CF does not correspond to the main subitem produced
cf_average <- cf_average[area_code==41, `:=`(cf = NA, literature = NA)]

cf_average[, `:=`(c08_1_share = NULL, c08_2_share = NULL, c08_3_share = NULL, cf_1 = NULL, cf_2 = NULL, cf_3 = NULL)]
rm(share_fb)

# Recalculate continental average CFs and apply where no country-specific value available
cf_average <- merge(cf_average, regions[, .(area_code, continent)],
                     by = "area_code",
                     all.x = TRUE)
cf_cont <- cf_average %>%
  group_by(continent, com_code, item, cf_type, unit) %>%
  summarize(cf = mean(cf, na.rm = TRUE)) %>%
  ungroup()
setnames(cf_cont,c("continent"),c("area"))
setDT(cf_cont)
cf_cont <- cf_cont[!area=='ROW' & !is.na(area)]
cf_average <- cf_average[!is.na(area_code)]
cf_average <- rbind(cf_average, cf_cont, fill=TRUE)

cf_average <- merge(cf_average, cf_cont[, .(continent = area, com_code, cf_type, c_cf = cf)],
                     by = c("continent", "com_code", "cf_type"), all.x = TRUE)
cf_average[is.na(cf), `:=`(cf = c_cf, literature = "Continental average based on FAO, ITTO and United Nations (2020)")]
cf_average[, `:=`(c_cf = NULL)]

# Apply world average CF where no continental average available
cf_wrld <- cf_cont %>% 
  group_by(com_code, cf_type) %>% 
  summarize(w_cf = mean(cf, na.rm = TRUE)) %>% 
  ungroup()
cf_average <- merge(cf_average, cf_wrld,
                     by = c("com_code", "cf_type"), all.x = TRUE)
cf_average[is.na(cf), `:=`(cf = w_cf, literature = "World average based on FAO, ITTO and United Nations (2020)")]
cf_average[cf== "NaN", `:=`(cf = w_cf, literature = "World average based on FAO, ITTO and United Nations (2020)")]
cf_average[, `:=`(w_cf = NULL, continent = NULL)]
cf_average <- cf_average[is.na(literature), `:=`(literature = "Continental average based on FAO, ITTO and United Nations (2020)")]
cf_average <- cf_average[is.na(description), `:=`(description = "product basic density")]
rm(cf_cont, cf_wrld)

# Put in right order and update cf_carbon_prep
cf_carbon_prep <- cf_carbon_prep[com_code != "c08"]
cf_carbon_prep <- rbind(cf_carbon_prep, cf_average, fill = TRUE)
rm(cf_average)


cat("\nStep 5: Build  cf_wdensity [odmt/m3p] for c17 wood chips and particles and c18 wood residues.\n")

# Read file
cf_use <- fread("inst/cf_use_tidy.csv")
cf_use_byprod <- cf_use[com_code %in% c("c17", "c18")]
cf_use_byprod <- cf_use_byprod %>% rename(cf_use = cf)

# Calculate continental average CFs (of type cf_use_odmt)
cf_odmt <- cf_carbon_prep[com_code %in% c("c17","c18")]
cf_odmt <- merge(cf_odmt, regions[, .(area_code, continent)],
                   by = "area_code",
                   all.x = TRUE)
cf_cont <- cf_odmt %>%
  group_by(continent, com_code, item, cf_type, subcom_code, unit) %>%
  summarize(cf = mean(cf, na.rm = TRUE)) %>%
  ungroup()
setnames(cf_cont,c("continent"),c("area"))
setDT(cf_cont)
cf_cont <- cf_cont[!area=='ROW' & !is.na(area)]

# Apply continental average CF where no country-specific value available
cf_odmt <- merge(cf_odmt, cf_cont[, .(continent = area, com_code, cf_type, c_cf = cf, subcom_code)],
                   by = c("continent", "com_code", "cf_type", "subcom_code"), all.x = TRUE)
cf_odmt[is.na(cf), `:=`(cf = c_cf, literature = "Continental average based on FAO, ITTO and United Nations (2020)")]
cf_odmt[, `:=`(c_cf = NULL)]

# Apply world average CF where no continental average available
cf_wrld <- cf_cont %>% 
  group_by(com_code, cf_type, subcom_code) %>% 
  summarize(w_cf = mean(cf, na.rm = TRUE)) %>% 
  ungroup()
cf_odmt <- merge(cf_odmt, cf_wrld,
                   by = c("com_code", "cf_type", "subcom_code"), all.x = TRUE)
cf_odmt[is.na(cf), `:=`(cf = w_cf, literature = "World average based on FAO, ITTO and United Nations (2020)")]
cf_odmt[, `:=`(w_cf = NULL, continent = NULL)]
rm(cf_cont, cf_wrld)
cf_odmt <- cf_odmt %>% rename(cf_odmt = cf)

# Prepare structure to calculate CFs
cf_byprod <- unique(cf_carbon_prep[com_code %in% c("c17", "c18"),
                                     .(area_code, area, com_code, item)])
cf_byprod[, `:=` (cf = NA, unit = "odmt/m3p", cf_type = "cf_wdensity", literature = "Based on FAO, ITTO and United Nations (2020)")]
cf_byprod <- cf_byprod[, `:=`(cf = as.numeric(cf))]
cf_byprod <- merge(cf_byprod,
                     cf_use_byprod[, .(area_code, area, com_code, item, cf_use, cf_use_unit = unit)],
                     by = c("area_code", "area", "com_code", "item"),all.x = TRUE)
cf_byprod <- merge(cf_byprod,
                    cf_odmt[, .(area_code, area, com_code, item, cf_odmt, cf_odmt_unit = unit)],
                    by = c("area_code", "area", "com_code", "item"),
                    all.x = TRUE)
rm(cf_odmt, cf_use_byprod, cf_use)

# Calculate wood density CF
cf_byprod[, `:=`(cf = 1 / (cf_odmt * cf_use))]
cf_byprod[, `:=`(cf_use = NULL, cf_use_unit = NULL, cf_odmt = NULL, cf_odmt_unit = NULL)]
cf_byprod <- cf_byprod[!is.na(area_code)]
cf_byprod <- merge(cf_byprod, regions[, .(area_code, continent)],
                 by = "area_code",
                 all.x = TRUE)
cf_cont <- cf_byprod %>%
  group_by(continent, com_code, item, cf_type, unit) %>%
  summarize(cf = mean(cf, na.rm = TRUE)) %>%
  ungroup()
setnames(cf_cont,c("continent"),c("area"))
setDT(cf_cont)
cf_cont <- cf_cont[!area=='ROW' & !is.na(area)]
cf_byprod[, `:=`(continent = NULL)]
cf_byprod <- rbind(cf_byprod, cf_cont, fill=TRUE)
cf_byprod <- cf_byprod[is.na(literature), `:=`(literature = "Based on FAO, ITTO and United Nations (2020)")]
rm(cf_cont)

# Update cf_carbon_prep
cf_carbon_prep <- cf_carbon_prep[com_code %nin% c("c17", "c18")]
cf_carbon_prep <- rbind(cf_carbon_prep, cf_byprod, fill = TRUE)
rm(cf_byprod)


cat("\nStep 6: Tidy the rest of cf_carbon_prep.\n")

cf_carbon_NA <- cf_carbon_prep[com_code %in% c("c04", "c05", "c09", "c10")]

# Calculate continental average CFs
cf_carbon_NA <- merge(cf_carbon_NA, regions[, .(area_code, continent)],
                   by = "area_code",
                   all.x = TRUE)
cf_cont <- cf_carbon_NA %>%
  group_by(continent, com_code, item, cf_type, subcom_code, unit) %>%
  summarize(cf = mean(cf, na.rm = TRUE)) %>%
  ungroup()
setnames(cf_cont,c("continent"),c("area"))
setDT(cf_cont)
cf_cont <- cf_cont[!area=='ROW' & !is.na(area)]

# Apply continental average CF where no country-specific value available
cf_carbon_NA <- merge(cf_carbon_NA, cf_cont[, .(continent = area, com_code, cf_type, c_cf = cf, subcom_code)],
                   by = c("continent", "com_code", "cf_type", "subcom_code"), all.x = TRUE)
cf_carbon_NA[is.na(cf), `:=`(cf = c_cf, literature = "Continental average based on FAO, ITTO and United Nations (2020)")]
cf_carbon_NA[, `:=`(c_cf = NULL)]

# Apply world average CF where no continental average available
cf_wrld <- cf_cont %>% 
  group_by(com_code, cf_type, subcom_code) %>% 
  summarize(w_cf = mean(cf, na.rm = TRUE)) %>% 
  ungroup()
cf_carbon_NA <- merge(cf_carbon_NA, cf_wrld,
                   by = c("com_code", "cf_type", "subcom_code"), all.x = TRUE)
cf_carbon_NA[is.na(cf), `:=`(cf = w_cf, literature = "World average based on FAO, ITTO and United Nations (2020)")]
cf_carbon_NA[, `:=`(w_cf = NULL, continent = NULL)]
rm(cf_cont, cf_wrld)

# Update cf_carbon_prep
cf_carbon_prep <- cf_carbon_prep[com_code %nin% c("c04", "c05", "c09", "c10")]
cf_carbon_prep <- rbind(cf_carbon_prep, cf_carbon_NA)
rm(cf_carbon_NA)

# Put in order and make units consistent
cf_carbon_prep <- cf_carbon_prep[order(cf_carbon_prep$com_code, cf_carbon_prep$area_code),]
cf_carbon_prep[unit %in% c("kg/m3", "kg/m3sw"), cf := cf / 1000]
cf_carbon_prep[unit == "kg/m3", `:=` (unit = "tonne/m3")]
cf_carbon_prep[unit == "kg/m3sw", `:=` (unit = "tonne/m3sw")]

# Write cf file for converting (bilateral data) items from tonnes to volume
# to be used in another script
cf_btd <- cf_carbon_prep[com_code %in% c("c03", "c09", "c10") & unit %in% c("tonne/m3", "m3rw/tonne")]

cf_btd <- cf_btd[com_code %in% c("c09", "c10"), `:=` (cf = 1 / cf)]
cf_btd <- cf_btd[com_code %in% c("c09", "c10"), `:=` (unit = "m3/tonne")]
cf_btd <- cf_btd[, `:=`(subitem = NULL, subcom_code = NULL)]

# Apply factor of 1.5 to c18 wood residues (UNECE and FAO, 2010)
cf_residues <- unique(cf_carbon_prep[com_code == "c18",
                      .(area_code, area, com_code, item)])
cf_residues[, `:=`(cf = 1.5, unit = "m3/tonne", cf_type = "cf_density", description = "volumen to weight",
                   literature = "UNECE and FAO (2010)")]
cf_btd <- rbind(cf_btd, cf_residues, fill = TRUE)
cf_btd <- cf_btd[!is.na(area_code)]

fwrite(cf_btd, "inst/cf_btd_tidy.csv")
rm(cf_residues, cf_btd)


cat("\nStep 7: Build wood basic density of sawnwood C, sawnwood NC, veneer and plywood based on their shipping weight.\n")

# Build structure to calculate wbd
wbd <- cf_carbon_prep[com_code %in% c("c04", "c05", "c06", "c07")]
wbd <- wbd[!is.na(area_code)]

# Assumption of shrinkage for all "0.5"
wbd <- wbd[, `:=` (shrinkage = "0.5")]
wbd <- wbd[, `:=`(shrinkage = as.numeric(shrinkage))]

# Calculate for each item based on specific assumption
# Calculate basic density for c04 (standard moisture content 15%)
wbd[com_code %in% c("c04"),
   `:=`(cf = cf * (100 - shrinkage) / (100 + 10))]
# calculate basic density for c05 (standard moisture content 12%)
wbd[com_code %in% c("c05"),
   `:=`(cf = cf * (100 - shrinkage) / (100 + 15))]
# calculate basic density for c06 and c07 (standard moisture content average between sawnwood C and NC, e.g. 12.5)
wbd[com_code %in% c("c06", "c07"),
   `:=`(cf = cf * (100 - shrinkage) / (100 + 12.5))]

wbd <- wbd[, `:=` (cf_type = "cf_wdensity", 
                   description = "wood basic density", 
                   literature = "Based on FAO, ITTO, United Nations (2020) and own assumption", 
                   shrinkage = NULL)]

# Update cf_carbon_prep
cf_carbon_prep <- cf_carbon_prep[com_code %nin% c("c04", "c05", "c06", "c07")]
cf_carbon_prep <- rbind(cf_carbon_prep, wbd, fill = TRUE)
rm(wbd)

cf_carbon_prep <- cf_carbon_prep[order(cf_carbon_prep$com_code, cf_carbon_prep$area_code),]


cat("\nStep 8: Complete with missing items.\n")

# Add missing items c11a, c11b, c11c, c11d, c12, c13, c15, c16, c19, c20
# There are reported in tonnes. Assumption: 10% mc (based on IPCC 2019)
# Therefore add 0.9 as density (oven dry mass over air dry mass)

missing_items <- products[unit == "tonnes"]
cf_missing <- data.table(expand.grid(area_code = c(regions$area_code), 
                              com_code = unique(missing_items$com_code)))
cf_missing[, `:=`(area = regions$area[match(cf_missing$area_code, regions$area_code)],
           item = products$item[match(cf_missing$com_code, products$com_code)])]
cf_missing <- cf_missing[, `:=`(unit = "tonne/tonne",
                                cf = "0.9",
                                cf_type = "cf_density",
                                description = "oven dry mass over air dry mass",
                                literature = "IPCC (2019)")]

# Update cf_carbon_prep
cf_carbon_prep <- rbind(cf_carbon_prep, cf_missing, fill = TRUE)
cf_carbon_prep <- cf_carbon_prep[order(cf_carbon_prep$com_code, cf_carbon_prep$area_code),]

rm(missing_items, cf_missing)

# Write density_prep
cf_density <- cf_carbon_prep[cf_type %in% c("cf_wdensity", "cf_pdensity", "cf_density")]
cf_density <- cf_density[!is.na(area_code)]
fwrite(cf_density, "inst/cf_density_tidy.csv")

rm(cf_carbon_prep, cf_density)


cat("\nLast step: Building CF carbon.\n")

# Upload files
cf_density <- fread("inst/cf_density_tidy.csv")
carbon_fraction <- fread("inst/carbon_fraction.csv")

# Merge with density factors
cf_carbon <- merge(cf_density, carbon_fraction[, .(com_code, subcom_code, carbon_fraction, carbon_cf, source)],
                   by = c("com_code", "subcom_code"),
                   all.x = TRUE)

# Use CF carbon if available
cf_carbon <- cf_carbon[!is.na(carbon_cf), `:=`(unit = "tC/tonne", cf = carbon_cf,
                                               description = "carbon conversion factor per air dry mass",
                                              literature = source)]

# For the rest, multiply density with carbon fraction
cf_carbon <- cf_carbon[is.na(carbon_cf), `:=`(unit = "tC/m3", cf = cf * carbon_fraction,
                                              description = "carbon conversion factor per air dry volumen",
                                              literature = source)]

# Tidy and save
cf_carbon <- cf_carbon[, .(area_code, area, com_code, item, subcom_code, subitem, unit, cf, cf_type, description,
                              literature, carbon_fraction = NULL, carbon_cf = NULL, source = NULL)]
cf_carbon <- cf_carbon[order(cf_carbon$com_code, cf_carbon$area_code),]
fwrite(cf_carbon, "inst/cf_carbon_tidy.csv")


# FEEDSTOCK ESTIMATE -------------------------------------------------------------

cat("\nTidy estimates for feedstock composition for pulp production.\n")

# Read file
pulp <- fread("inst/pulp_feedstock_raw.csv")

# Apply EUR continental average to EUR countries
pulp[, `:=`(continent = regions$continent[match(pulp$area_code, regions$area_code)])]
pulp[continent == "EU", `:=`(continent = "EUR")]
pulp[, `:=`(roundwood = if_else(!is.na(roundwood), roundwood, 
                                roundwood[match(paste(pulp$continent, pulp$proc_code), paste(pulp$area, pulp$proc_code))]),
            chips = if_else(!is.na(chips), chips, 
                            chips[match(paste(pulp$continent, pulp$proc_code), paste(pulp$area, pulp$proc_code))]))]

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