
library("data.table")
library(tidyverse)
source("R/01_tidy_functions.R")

regions <- fread("inst/regions.csv")
regions <- regions[forbio==TRUE]
items <- fread("inst/products.csv")
items <- items[-c(10), ]

years <- 1997:2017

# Supply ------------------------------------------------------------------

cbs <- readRDS("data/cbs_trade_bal.rds")
sup_structure <- fread("inst/sup.csv")
shares <- fread("inst/mb_sup_tidy.csv")


cat("Allocate production to supplying processes.\n")

# Allocate production of main product to multi-output processes
shares <- merge(shares, sup_structure[type=="100%", c("proc_code", "com_code")],
  by = "proc_code", all.x = TRUE)

# Allocate production to supplying processes
# including double-counting in the case of by-products
sup <- merge(
  cbs[, .(area_code, area, year, com_code, item, production)],
  sup_structure[com_code %in% unique(cbs$com_code)],
  by = c("com_code", "item"), all = TRUE, allow.cartesian = TRUE)

# Downscale double-counted black liquor production ---------------------------------------------
cat("Calculate supply shares of black liquor for multi-output processes.\n")

# calculate black liquor from dissolving pulp production
data_p11d <- sup[proc_code == "p11d" & com_code == "c11d"]
data_p11d[, `:=`(com_code = "c20", item = "Black liquor", production = production * 1.75)]

# calculate black liquor from chem. wood pulp production
data_p11a <- sup[proc_code == "p11a" & com_code == "c20"]

data_p11a <- merge(data_p11a, data_p11d[, .(production, area_code, year)], by = c("area_code", "year"))
data_p11a[, `:=`(production.x = na_sum(production.x, - production.y))]

data_p11a[, `:=`(production.y = NULL)]
data_p11a <- data_p11a %>%
  rename(production = production.x)

# Downscale double-counted chips and residues production -----------------------------------------
cat("Calculate supply shares of chips and residues for multi-output processes.\n")

shares <- merge(shares, cbs[, .(area_code, year, com_code, production)],
  by = c("area_code", "com_code"), allow.cartesian = TRUE)

# Derive roundwood equivalents (rwe) and calculate process-specific by-products production
shares[, rwe := production / product]
shares[, `:=`(chips = round(chips * rwe), residues = round(residues * rwe),
  product = production, production = NULL, rwe = NULL)]

# Comparison with reported (CBS) data
shares <- merge(shares, 
                shares[, list(chips_total = sum(chips, na.rm = TRUE),
                              residues_total = sum(residues, na.rm = TRUE)),
                       by = c("area_code","year")],
                by = c("area_code","year"), all.x = TRUE)
shares <- merge(shares, cbs[com_code=="c17", .(area_code, year, chips_cbs = production)],
                by = c("area_code","year"), all.x = TRUE)
shares <- merge(shares, cbs[com_code=="c18", .(area_code, year, residues_cbs = production)],
                by = c("area_code","year"), all.x = TRUE)

# Change units chips_cbs and residues_cbs from m3p to m3sw
cf <- fread("inst/cf_use_tidy.csv")
cf <- cf[com_code %in% c("c17", "c18"), .(com_code, area_code, cf)]
cf[, com_code := ifelse(com_code=="c17", "cf_chips", "cf_residues")]
cf <- cf %>% spread(key = com_code, value = cf)
shares <- merge(shares, cf, by = c("area_code"), all.x = TRUE)
shares[, `:=`(chips_cbs = round(chips_cbs / cf_chips), 
              residues_cbs = round(residues_cbs / cf_residues))]


# Calculate CBS-based scaled, gaps and surplus production  -----------------------------------------

# Calculate reported scaled production 
shares[, `:=`(chips_scaled = chips_cbs*(chips/chips_total), 
              residues_scaled = residues_cbs*(residues/residues_total))]

# Calculate gaps (CBS < MB ; negative values)
shares[, `:=`(chips_diff = na_sum(chips_scaled, - chips), residues_diff = na_sum(residues_scaled, - residues))]
shares[chips_diff > 0, `:=`(chips_diff = NA)]
shares[residues_diff > 0, `:=`(residues_diff = NA)]
shares <- shares %>%
  rename(chips_gap = chips_diff,
         residues_gap = residues_diff)

# Calculate surplus (CBS > MB ; positive values)
shares[, `:=`(chips_diff = na_sum(chips_scaled, - chips), residues_diff = na_sum(residues_scaled, - residues))]
shares[chips_diff < 0, `:=`(chips_diff = NA)]
shares[residues_diff < 0, `:=`(residues_diff = NA)]
shares <- shares %>%
  rename(chips_surplus = chips_diff,
         residues_surplus = residues_diff)



# Allocation ---------------------------------------------------------------------------------------


# Convert units from m3sw into m3p
shares[, `:=`(chips_scaled = round(chips_scaled * cf_chips), 
              residues_scaled = round(residues_scaled * cf_residues),
              chips = round(chips * cf_chips), 
              residues = round(residues * cf_residues),
              chips_gap = round(chips_gap * cf_chips), 
              residues_gap = round(residues_gap * cf_residues),
              chips_surplus = round(chips_surplus * cf_chips), 
              residues_surplus = round(residues_surplus * cf_residues))]

# Case 1A: surplus chips
# If there is surplus, allocate chips to processes in "sup_reported"
# And allocate chips_surplus to pxy in "sup_reported"
sup_reported <- merge(sup, shares[!is.na(chips_surplus) & chips_surplus > 0, .(area_code, proc_code, year, chips)], 
                      by = c("area_code", "proc_code", "year"), all = TRUE)
sup_reported[proc_code %in% c("p04","p05","p06","p07") & com_code=="c17" & is.finite(chips), 
             production := chips]
sup_reported[, `:=`(chips = NULL)]

chips_pxy <- merge(unique(shares[!is.na(chips_surplus) & chips_surplus > 0,
                             .(area_code, proc_code = "pxy", year, com_code = "c17", production = chips_surplus, 
                               process = "Unknown source", type = NA)]), unique(sup[, .(area_code, area, com_code, item)]), 
               by = c("area_code", "com_code"), all.x = TRUE)
chips_pxy <- chips_pxy %>% 
  group_by(area_code, com_code, proc_code, year, process, type, area, item) %>%
  summarize(production = na_sum(production))
sup_reported <- rbindlist(list(sup_reported, chips_pxy), use.names = TRUE)

# Case 1B: surplus residues
# If there is surplus, allocate residues to processes in "sup_reported"
# And allocate residues_surplus to pxy in "sup_reported"
sup_reported <- merge(sup_reported, shares[!is.na(residues_surplus) & residues_surplus > 0, 
                                           .(area_code, proc_code, year, residues)], 
                      by = c("area_code", "proc_code", "year"), all = TRUE)
sup_reported[proc_code %in% c("p04","p05","p06","p07") & com_code=="c18" & is.finite(residues), 
             production := residues]
sup_reported[, `:=`(residues = NULL)]

residues_pxy <- merge(unique(shares[!is.na(residues_surplus) & residues_surplus > 0,
                                 .(area_code, proc_code = "pxy", year, com_code = "c18", production = residues_surplus, 
                                   process = "Unknown source", type = NA)]), unique(sup[, .(area_code, area, com_code, item)]), 
                   by = c("area_code", "com_code"), all.x = TRUE)
residues_pxy <- residues_pxy %>% 
  group_by(area_code, com_code, proc_code, year, process, type, area, item) %>%
  summarize(production = na_sum(production))
sup_reported <- rbindlist(list(sup_reported, residues_pxy), use.names = TRUE)

# Case 2A: gap chips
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

# Case 2B: gap residues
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


# Merge sup_reported and sup_bal into one single sup table------------------------------
sup <- merge(sup_reported, sup_bal[, .(com_code, item, area_code, area, year, proc_code, process, type, production_bal = production)], 
                 by = c("com_code", "item", "area_code", "area", "year", "proc_code", "process", "type"), all = TRUE)
sup[, `:=`(production = na_sum(production, production_bal))]
sup[, `:=`(production_bal = NULL)]


# Adapt and re-balance CBS -----------------------------------------------------------
cbs <- merge(cbs, sup[, list(production_new = na_sum(production)), 
  by = c("area_code", "com_code", "year")], by = c("area_code", "com_code", "year"),
  all = TRUE)
cbs[, bal_byprod := round(na_sum(production_new, -production))]
cbs[, `:=`(total_supply = na_sum(production, bal_byprod, imports), bal_prod = 0,
  dom_supply = na_sum(production, bal_byprod, imports, -exports), production_new = NULL)]
cbs[dom_supply < 0, `:=`(bal_prod = -dom_supply, dom_supply = 0, 
  total_supply = na_sum(production, bal_byprod, bal_prod, imports))]


# Adapt sup_bal
# Add supply from unknown sources (for gaps in dom_supply coming from exp > prod + imp)
sup_bal_prod <- merge(
  cbs[, .(com_code, item, area_code, area, year, production = bal_prod)],
  unique(sup_structure[com_code %in% unique(cbs$com_code), 
                       .(proc_code = "pxy", process = "Unknown source", com_code, item, type = NA)]),
  by = c("com_code", "item"), all.x = TRUE)
sup_bal_prod <- sup_bal_prod[production != 0 & !is.na(production)]
sup_bal <- bind_rows(sup_bal, sup_bal_prod)
sup_bal <- sup_bal[, list(production = na_sum(production)), 
                   by = c("com_code", "item", "area_code", "area", "year", "proc_code", "process", "type")]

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



# Store results ------------------------------------------------------------------------

saveRDS(sup_reported, "data/sup_reported.rds")
saveRDS(sup_bal, "data/sup_bal.rds")
saveRDS(sup, "data/sup.rds")
saveRDS(cbs, "data/cbs_bal.rds")
