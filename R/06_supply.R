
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


fbs[, `:=`(exports = round(exports, 3),
           imports = round(imports, 3))]

# Adapt and re-balance FBS
fbs[na_sum(production, imports, -exports) < 0, 
    `:=`(production = production - na_sum(production, imports, -exports))]

fbs[, `:=`(domestic_supply = production)]
fbs[, `:=`(supply = na_sum(domestic_supply, imports))]
fbs[, `:=`(domestic_use = na_sum(supply, -exports))]
fbs[, `:=`(use = na_sum(domestic_use, exports))]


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



cat("Step 2: Estimate recovered pulp production.\n")

# Calculate black liquor from dissolving pulp production
recovered_paper <- fbs[com_code == "c12" & year %in% years]
recovered_pulp <- CJ(com_code = "c13", item = "Recovered fibre pulp", 
                     area_code = regions$area_code, year = years,
                     proc_code = "p13", process = "Recovered pulp production", type = "100%") 
recovered_pulp[, area := regions$area[match(recovered_pulp$area_code, regions$area_code)]]
recovered_pulp <- merge(recovered_pulp, recovered_paper[,.(area_code,year,paper = production)], 
                        by = c("area_code","year"), all.x = TRUE)
recovered_pulp[, `:=`(production = paper * 0.85, paper = NULL)]

sup_recovered_pulp <- merge(sup[com_code == "c13"], recovered_pulp[, .(area_code,year,proc_code, production_est = production)], 
                            by=c("area_code","proc_code","year"), all.x=TRUE)
sup_recovered_pulp[, `:=`(
  production = pmax(production, production_est, na.rm = TRUE),
  production_est = NULL
)]

sup <- rbind(sup[com_code != "c13"], sup_recovered_pulp)

rm(recovered_pulp, recovered_paper, sup_recovered_pulp)



cat("Step 3: Downscale double-counted black liquor production.\n")

# Calculate black liquor from dissolving pulp production
data_p11d <- sup[proc_code == "p11d" & com_code == "c11d"]
data_p11d[, `:=`(com_code = "c20", item = "Black liquor", production = production * 1.75)]

# Calculate black liquor from chem. wood pulp production
data_p11a <- sup[proc_code == "p11a" & com_code == "c20"]

data_p11a <- merge(data_p11a, data_p11d[, .(production, area_code, year)], by = c("area_code", "year"))
data_p11a[, `:=`(production = pmax(na_sum(production.x, - production.y), 0))]
data_p11a[, `:=`(production.x = NULL, production.y = NULL)]

black <- rbind(data_p11d, data_p11a)
sup <- rbind(sup[com_code != "c20"], black)
rm(data_p11a, data_p11d, black)


cat("Step 4: Downscale multi-counted wood chips and particles, and wood residues production.\n")

# Allocate production of main product of 'share' processes to its respective processes
shares <- fread("inst/mb_sup_tidy.csv")
shares <- merge(shares, sup_structure[type=="100%", c("proc_code", "com_code")],
                by = "proc_code", all.x = TRUE)

shares <- merge(shares, fbs[, .(area_code, year, com_code, production)],
                by = c("area_code", "com_code"), allow.cartesian = TRUE)


# Derive roundwood equivalents (rwe) and calculate process-specific byproducts production
shares[, rwe := production / product]
shares[, `:=`(chips = round(chips * rwe), residues = round(residues * rwe),
              product = production, production = NULL)]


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


# convert chips and residues from m3p to rwe
# assuming that residues have a 15% lower density than chips
# cf <- fread("inst/cf_use_tidy.csv")[com_code %in% c("c04","c05","c06","c07")]
# cf_chips <- fread("inst/cf_density_tidy.csv")[com_code=="c17" & unit=="m3/m3"]
cf_chips <- fread("inst/cf_density_tidy.csv")[com_code %in% c("c03", "c17", "c18")]
# Convert t/m3p into m3rwe/m3p
c03 <- cf_chips[com_code == "c03", .(area_code, cf_c03 = cf)]
cf_chips[c03, on = .(area_code), 
         cf := ifelse(com_code %in% c("c17", "c18"), cf / i.cf_c03, cf)]
cf_chips <- cf_chips[com_code != "c03"][, unit := "m3/m3"]
# Pivot the table to wide format
cf_chips <- dcast(cf_chips, area_code ~ com_code, value.var = "cf")
# merge with shares
shares <- merge(shares, cf_chips, by="area_code", all.x = TRUE)
shares[, `:=`(chips_fbs_rwe = chips_fbs / c17, residues_fbs_rwe = residues_fbs / c18)]
shares[, `:=`(by_products_total_fbs_rwe = chips_fbs_rwe + residues_fbs_rwe,
              by_products_total = chips_total + residues_total)]

# use estimated chips and residues production data for these 4 processes as the baseline
shares[, `:=`(chips_final = chips * c17, residues_final = residues * c18)]

# Calculate remaining chips and residues production which is not yet covered
shares <- merge(shares, 
                shares[, .(
                  chips_final_total = na_sum(chips_final),
                  residues_final_total = na_sum(residues_final)
                  ), by = .(area_code, area, year)],
                by = c("area_code", "area", "year"), all.x = TRUE)

shares[, ':='(chips_remainder_total = chips_fbs - chips_final_total, 
              residues_remainder_total = residues_fbs - residues_final_total)]

# Downscale chips production and increase residues production, if more of the 
# latter is produced according to fbs than according to our own estimates
shares[(residues_remainder_total > 0) & (residues_fbs_rwe < by_products_total), 
       ':='(residues_final = (chips + residues) * c18 * residues_fbs_rwe / by_products_total,
            chips_final = ((chips + residues) * (1 - residues_fbs_rwe / by_products_total)) * c17)]

shares[(residues_remainder_total > 0) & (residues_fbs_rwe > by_products_total), 
       ':='(residues_final = (chips + residues) * c18,
            chips_final = 0)]

shares[(chips_remainder_total > 0) & (residues_remainder_total < 0), 
       ':='(residues_final = residues / residues_total * residues_fbs,
            chips_final = ((chips + residues) - (residues / residues_total * residues_fbs) / c18) * c17)]


# Re-calculate remaining chips and residues production which is not yet covered
shares <- shares[, `:=`(chips_final_total = NULL, residues_final_total = NULL, 
                        chips_remainder_total = NULL, residues_remainder_total = NULL)]
shares <- merge(shares, 
                shares[, .(
                  chips_final_total = na_sum(chips_final),
                  residues_final_total = na_sum(residues_final)
                ), by = .(area_code, area, year)],
                by = c("area_code", "area", "year"), all.x = TRUE)


# Merge with sup
sup <- merge(sup, shares[, .(area_code, proc_code, year, chips_final, residues_final)], 
             by = c("area_code", "proc_code", "year"), all = TRUE)

sup[proc_code %in% c("p04","p05","p06","p07") & com_code=="c17" & is.finite(chips_final), 
    production := chips_final]
sup[proc_code %in% c("p04","p05","p06","p07") & com_code=="c18" & is.finite(residues_final), 
    production := residues_final]

sup[, `:=`(chips_final = NULL, residues_final = NULL)]


# Allocate remainders to p18 - Wood chips production
remainder <- unique(shares[, ':='(chips_remainder = chips_fbs - chips_final_total, 
                                  residues_remainder = residues_fbs - residues_final_total)])
remainder <- unique(shares[, .(area_code, area, year, chips_remainder, residues_remainder)])

sup <- merge(sup, remainder[, .(area_code, year, chips_remainder, residues_remainder)], 
             by = c("area_code", "year"), all = TRUE)

sup[proc_code == "p18" & com_code=="c17", production := pmax(chips_remainder, 0)]
sup[proc_code == "p18" & com_code=="c18", production := pmax(residues_remainder, 0)]

sup[, `:=`(chips_remainder = NULL, residues_remainder = NULL)]

sup[, `:=`(production = round(production, 3))]


# Adapt and re-balance FBS
fbs <- merge(fbs, sup[production>0, list(production_new = na_sum(production)), by = c("area_code", "area", "com_code", "item", "year")], 
             by = c("area_code", "area", "com_code", "item", "year"),
             all = TRUE)
fbs[, `:=`(production = production_new, production_new = NULL)]

fbs[, `:=`(domestic_supply = production)]
fbs[, `:=`(supply = na_sum(domestic_supply, imports))]
fbs[, `:=`(domestic_use = na_sum(supply, -exports))]
fbs[, `:=`(use = na_sum(domestic_use, exports))]



# Store results ------------------------------------------------------------------------

saveRDS(sup, "data/sup.rds")
saveRDS(fbs, "data/fbs_bal.rds")
