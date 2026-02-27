
library("data.table")
library("tidyverse")
source("R/01_tidy_functions.R")

regions <- fread("inst/regions.csv")
regions <- regions[forbio==TRUE]
items <- fread("inst/items.csv")[1:23]
processes <- fread("inst/processes.csv")


# Supply ------------------------------------------------------------------

fbs <- readRDS("data/fbs_trade_bal.rds")
sup_structure <- fread("inst/sup.csv")
shares <- fread("inst/mb_sup_tidy.csv")


cat("\nStep 1: Allocate production to supplying processes.\n")

# Exclude type "rest" (to be calculated in use table)
sup_structure <- sup_structure[type != "rest"]

# Create sup structure based on FBS
sup_fbs <- merge(
  fbs[, .(area_code, area, year, com_code, item, production)],
  sup_structure[com_code %in% unique(fbs$com_code)],
  by = c("com_code", "item"), all = TRUE, allow.cartesian = TRUE)

# Create supply table template for p04-p07
sup <- data.table(expand.grid(area_code = c(regions$area_code), year = years,
                              com_code = unique(sup_structure$com_code)))
sup[, `:=`(area = regions$area[match(sup$area_code, regions$area_code)],
           item = items$item[match(sup$com_code, items$com_code)])]
sup <- merge(
  sup[, .(area_code, area, year, com_code, item)],
  sup_structure[, .(proc_code, process, com_code, item, type)],
  all = TRUE, allow.cartesian = TRUE)
sup_byprod <- sup[proc_code %in% c("p04", "p05", "p06", "p07")]

sup_fbs_byprod <- sup_fbs[com_code %in% c("c04", "c05", "c06", "c07", "c17", "c18")]
sup_fbs_byprod <- merge(
  sup_byprod,
  sup_fbs_byprod,
  by = c ("com_code", "item", "area_code", "area", "year", "proc_code", "process", "type"),
  all.x = TRUE
)
sup <- rbind(sup_fbs[proc_code %nin% c("p04", "p05", "p06", "p07")], sup_fbs_byprod)

rm(sup_byprod, sup_fbs, sup_fbs_byprod)


cat("Step 2: Downscale double-counted black liquor production.\n")

# Calculate black liquor from dissolving pulp production
data_p11d <- sup[proc_code == "p11d" & com_code == "c11d"]
data_p11d[, `:=`(com_code = "c20", item = "Black liquor", production = production * 1.75)]

# Calculate black liquor from chem. wood pulp production
data_p11a <- sup[proc_code == "p11a" & com_code == "c20"]

data_p11a <- merge(data_p11a, data_p11d[, .(production, area_code, year)], by = c("area_code", "year"))
data_p11a[, `:=`(production = na_sum(production.x, - production.y))]
data_p11a[, `:=`(production.x = NULL, production.y = NULL)]

black <- rbind(data_p11d, data_p11a)
sup <- rbind(sup[com_code != "c20"], black)
rm(data_p11a, data_p11d, black)


cat("Step 3: Downscale double-counted wood chips and particles, and wood residues production.\n")

# Allocate production of main product of 'share' processes to its respective processes
shares <- merge(shares, sup_structure[type=="100%", c("proc_code", "com_code")],
                by = "proc_code", all.x = TRUE)

shares <- merge(shares, fbs[, .(area_code, year, com_code, production)],
                by = c("area_code", "com_code"), allow.cartesian = TRUE)

## Step 3a
# Derive roundwood equivalents (rwe) and calculate process-specific byproducts production
shares[, rwe := production / product]
shares[, `:=`(chips = round(chips * rwe), residues = round(residues * rwe),
              product = production, production = NULL, rwe = NULL)]

## Step 3b
# Comparison with reported (FBS) data
shares <- merge(shares, 
                shares[, list(chips_total = sum(chips, na.rm = TRUE),
                              residues_total = sum(residues, na.rm = TRUE)),
                       by = c("area_code","year")],
                by = c("area_code","year"), all.x = TRUE)

shares <- merge(shares, fbs[com_code=="c17", .(area_code, year, chips_fbs = production)],
                by = c("area_code","year"), all.x = TRUE)
shares <- merge(shares, fbs[com_code=="c18", .(area_code, year, residues_fbs = production)],
                by = c("area_code","year"), all.x = TRUE)

# Calculate (FBS) reported scaled production
shares[, `:=`(chips_scaled = round(chips_fbs*(chips/chips_total)), 
              residues_scaled = round(residues_fbs*(residues/residues_total)))]

## Step 3c
# Calculate gaps (FBS < MB ; negative values)
shares[, `:=`(chips_diff = na_sum(chips_scaled, - chips), residues_diff = na_sum(residues_scaled, - residues))]
shares[chips_diff >= 0, `:=`(chips_diff = NA)]
shares[residues_diff >= 0, `:=`(residues_diff = NA)]
shares <- shares %>%
  rename(chips_gap = chips_diff,
         residues_gap = residues_diff)

# Calculate surplus (FBS > MB ; positive values)
shares[, `:=`(chips_diff = na_sum(chips_scaled, - chips), residues_diff = na_sum(residues_scaled, - residues))]
shares[chips_diff < 0, `:=`(chips_diff = NA)]
shares[residues_diff < 0, `:=`(residues_diff = NA)]
shares <- shares %>%
  rename(chips_surplus = chips_diff,
         residues_surplus = residues_diff)

## Step 3d
# Allocation of byproducts - Case 1A: surplus chips
# If there is surplus, allocate chips to processes in "sup_reported"
# And allocate chips_surplus to pxy in "sup_reported"
sup_reported <- merge(sup, shares[!is.na(chips_surplus) & chips_surplus >= 0,
                                  .(area_code, proc_code, year, chips)], 
                      by = c("area_code", "proc_code", "year"), all = TRUE)

sup_reported[proc_code %in% c("p04","p05","p06","p07") & com_code=="c17" & is.finite(chips), 
             production := chips]
sup_reported[, `:=`(chips = NULL)]

chips_pxy <- merge(unique(shares[!is.na(chips_surplus) & chips_surplus >= 0,
                                 .(area_code, proc_code = "pxy", year, com_code = "c17", production = chips_surplus, 
                                   process = "Unknown source", type = NA)]), unique(sup[, .(area_code, area, com_code, item)]), 
                   by = c("area_code", "com_code"), all.x = TRUE)
chips_pxy <- chips_pxy %>% 
  group_by(area_code, com_code, proc_code, year, process, type, area, item) %>%
  summarize(production = na_sum(production))
sup_reported <- rbindlist(list(sup_reported, chips_pxy), use.names = TRUE)

# Allocation of byproducts - Case 1B: surplus residues
# If there is surplus, allocate residues to processes in "sup_reported"
# And allocate residues_surplus to pxy in "sup_reported"
sup_reported <- merge(sup_reported, shares[!is.na(residues_surplus) & residues_surplus >= 0, 
                                           .(area_code, proc_code, year, residues)], 
                      by = c("area_code", "proc_code", "year"), all = TRUE)
sup_reported[proc_code %in% c("p04","p05","p06","p07") & com_code=="c18" & is.finite(residues), 
             production := residues]
sup_reported[, `:=`(residues = NULL)]

residues_pxy <- merge(unique(shares[!is.na(residues_surplus) & residues_surplus >= 0,
                                    .(area_code, proc_code = "pxy", year, com_code = "c17", production = residues_surplus, 
                                      process = "Unknown source", type = NA)]), unique(sup[, .(area_code, area, com_code, item)]), 
                      by = c("area_code", "com_code"), all.x = TRUE)
residues_pxy <- residues_pxy %>% 
  group_by(area_code, com_code, proc_code, year, process, type, area, item) %>%
  summarize(production = na_sum(production))
sup_reported <- rbindlist(list(sup_reported, residues_pxy), use.names = TRUE)

# Allocation of byproducts - Case 2A: gap chips
# If there is a gap, allocate chips_scaled to process in "sup_reported"
# And allocate chips_gap to process in "sup_bal"
sup_reported <- merge(sup_reported, shares[!is.na(chips_gap) & chips_gap < 0, 
                                           .(area_code, proc_code, year, chips_scaled)], 
                      by = c("area_code", "proc_code", "year"), all = TRUE)
sup_reported[proc_code %in% c("p04","p05","p06","p07") & com_code=="c17" & is.finite(chips_scaled), 
             production := chips_scaled]
sup_reported[, `:=`(chips_scaled = NULL)]

sup_bal <- merge(sup, shares[, .(area_code, proc_code, year, chips_gap)],
                 by = c("area_code", "proc_code", "year"), all = TRUE)

sup_bal[, `:=`(production = 0)]
sup_bal[proc_code %in% c("p04","p05","p06","p07") & com_code=="c17" & is.finite(chips_gap), 
        production := chips_gap]
sup_bal[, `:=`(chips_gap = NULL)]

# Allocation of byproducts - Case 3A: total gap chips
# If FBS is NA, allocate chips_gap to process in "sup_bal"
sup_bal <- merge(sup, shares[, .(area_code, proc_code, year, chips_gap)], 
                 by = c("area_code", "proc_code", "year"), all = TRUE)
sup_bal[, `:=`(production = 0)]
sup_bal[proc_code %in% c("p04","p05","p06","p07") & com_code=="c17" & is.finite(chips_gap), 
        production := chips_gap]
sup_bal[, `:=`(chips_gap = NULL)]

# Allocation of byproducts - Case 2B: gap residues
# If there is residues_gap, allocate residues_scaled to process in "sup_reported"
# And allocate residues_gap to process in "sup_bal"
sup_reported <- merge(sup_reported, shares[!is.na(residues_gap) & residues_gap < 0, 
                                           .(area_code, proc_code, year, residues_scaled)], 
                      by = c("area_code", "proc_code", "year"), all = TRUE)
sup_reported[proc_code %in% c("p04","p05","p06","p07") & com_code=="c18" & is.finite(residues_scaled), 
             production := residues_scaled]
sup_reported[, `:=`(residues_scaled = NULL)]
sup_reported <- sup_reported[, .(com_code, item, area_code, area, year, proc_code, process, type, production)]

sup_bal <- merge(sup_bal, shares[, .(area_code, proc_code, year, residues_gap)], 
                 by = c("area_code", "proc_code", "year"), all = TRUE)
sup_bal[proc_code %in% c("p04","p05","p06","p07") & com_code=="c18" & is.finite(residues_gap), 
        production := residues_gap]
sup_bal[, `:=`(residues_gap = NULL)]
sup_bal <- sup_bal[production != 0]
sup_bal[, `:=`(production = -production)]
sup_bal <- sup_bal[, .(com_code, item, area_code, area, year, proc_code, process, type, production)]
sup_bal <- sup_bal[!(year %nin% years), ]

rm(chips_pxy, residues_pxy)


cat("\nStep 4: Merge intermediary supply totals into one.\n")

sup <- merge(sup_reported, sup_bal[, .(com_code, item, area_code, area, year, proc_code, process, type, production_bal = production)], 
             by = c("com_code", "item", "area_code", "area", "year", "proc_code", "process", "type"), all = TRUE)
sup[, `:=`(production = na_sum(production, production_bal))]
sup[, `:=`(production_bal = NULL)]


# Update FBS -----------------------------------------------------------


cat("\nStep 5: Adapt and re-balance FBS.\n")

fbs <- merge(fbs, sup[, list(production_new = na_sum(production)), 
  by = c("area_code", "com_code", "year")], by = c("area_code", "com_code", "year"),
  all = TRUE)

fbs[, bal_byprod := round(na_sum(production_new, -production))]

fbs[, `:=`(bal_prod = 0, production_new = NULL)]
fbs[na_sum(production, bal_byprod, imports, -exports) < 0, 
    `:=`(bal_prod = -na_sum(production, bal_byprod, imports, -exports))]

fbs[, `:=`(domestic_supply = na_sum(production, bal_byprod, bal_prod))]
fbs[, `:=`(supply = na_sum(domestic_supply, imports))]
fbs[, `:=`(domestic_use = na_sum(supply, -exports))]
fbs[, `:=`(use = na_sum(domestic_use, exports))]



# Update Supply  -----------------------------------------------------------


cat("\nStep 6: Adapt sup_bal and sup.\n")

# Add supply from unknown sources to sup_bal
# for gaps in dom_supply coming from exp > prod + imp
sup_bal_prod <- merge(
  fbs[, .(com_code, item, area_code, area, year, production = bal_prod)],
  unique(sup_structure[com_code %in% unique(fbs$com_code), 
                       .(proc_code = "pxy", process = "Unknown source", com_code, item, type = NA)]),
  by = c("com_code", "item"), all.x = TRUE)
sup_bal_prod <- sup_bal_prod[production != 0 & !is.na(production)]
sup_bal <- bind_rows(sup_bal, sup_bal_prod)
sup_bal <- sup_bal[, list(production = na_sum(production)), 
                   by = c("com_code", "item", "area_code", "area", "year", "proc_code", "process", "type")]
rm(sup_structure)

# Adapt sup
sup <- merge(sup, sup_bal_prod[, 
                          .(com_code, item, area_code, area, year, proc_code, process, type, production_bal = production)], 
             by = c("com_code", "item", "area_code", "area", "year", "proc_code", "process", "type"), all = TRUE)
sup[, `:=`(production = na_sum(production, production_bal))]
sup[, `:=`(production_bal = NULL)]

# All files should cover the defined period
sup <- sup[year %in% years]
sup_reported <- sup_reported[year %in% years]
sup_bal <- sup_bal[year %in% years]

rm(items, regions, shares, sup_bal_prod)


# Store results ------------------------------------------------------------------------

saveRDS(sup_reported, "data/sup_reported.rds")
saveRDS(sup_bal, "data/sup_bal.rds")
saveRDS(sup, "data/sup.rds")
saveRDS(fbs, "data/fbs_bal.rds")
