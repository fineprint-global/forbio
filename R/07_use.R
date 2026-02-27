
library("data.table")
library("tidyverse")
library("Matrix")
source("R/01_tidy_functions.R")

regions <- fread("inst/regions.csv")
regions <- regions[forbio==TRUE]
items <- fread("inst/items.csv")[1:23]
processes <- fread("inst/processes.csv")


fbs <- readRDS("data/fbs_bal.rds")
fbs[, processing := supply]
sup <- readRDS("data/sup.rds")
feedstock <- fread("inst/use.csv")
source_use <- fread("inst/source_use.csv")


# Use ---------------------------------------------------------------------

# Create long use table
use <- data.table(expand.grid(area_code = regions$area_code, year = years, 
                              com_code = sort(unique(feedstock$com_code))))
use[, `:=`(area = regions$area[match(use$area_code, regions$area_code)],
  item = items$item[match(use$com_code, items$com_code)])]
use <- merge(
  use[, .(area_code, area, year, com_code, item)],
  feedstock[, .(proc_code, process, com_code, item, type)],
  all = TRUE, allow.cartesian = TRUE)
use[, use := NA_real_]

cat("Step 1: Build CFs for each input-output combination. Applies to items:\n\t",
    paste0(unique(use[type %in% c("cf", "cf_cnc", "cf_pellets", "cf_board", "cf_pulp"), item]), 
           collapse = "; "), "\n...used for processes... \n\t",
    paste0(unique(use[type %in% c("cf", "cf_cnc", "cf_pellets", "cf_board", "cf_pulp"), process]), 
           collapse = "; "), ".\n", sep = "")

# Read conversion factors
cf <- fread("inst/cf_use_tidy.csv")

# Conversion factors for each input-output combination
cf <- merge(source_use[type %in% c("cf", "cf_cnc", "cf_board", "cf_pulp"), 
                        .(proc_code, process, source_code, source, com_code, item)], 
  cf[, .(com_code, item, source_code, source, area_code, area, unit, cf)], 
  by = c("source_code", "source", "com_code", "item"), all.x = TRUE)

# Conversion factors for pellets
cf_use <- fread("inst/cf_use_tidy.csv")
cf_out <- cf_use[com_code=="c15"]
cf_in <- cf_use[com_code %in% source_use[type=="cf_pellets", source_code]]
cf_in[unit=="m3rw/m3p", `:=`(cf = 1 / cf, unit = "m3p/m3sw")]

cf_pellets <- merge(source_use[type=="cf_pellets"], 
  cf_in[, .(area_code,source_code=com_code,cf_in=cf)],
  by = c("source_code"), allow.cartesian = TRUE)
cf_pellets <- merge(cf_pellets, 
  cf_out[, .(area_code,com_code,cf_out=cf)],
  by = c("area_code", "com_code"))
cf_pellets[, cf := (cf_in * cf_out)]
cf_pellets[, `:=`(unit = "m3p/tonne", cf_in = NULL, cf_out = NULL, type = NULL,
  area = regions$area[match(cf_pellets$area_code, regions$area_code)])]
cf <- rbind(cf[!item %in% cf_pellets$item], cf_pellets)

# Conversion factors for pulp
cf_out <- cf_use[grepl("c11", com_code)]
cf_in <- cf_use[com_code %in% source_use[type=="cf_pulp", source_code]]
cf_in[unit=="m3rw/m3p", `:=`(cf = 1 / cf, unit = "m3p/m3sw")]

cf_pulp <- merge(source_use[type=="cf_pulp"], 
  cf_in[, .(area_code, source_code=com_code, cf_in = cf)],
  by = c("source_code"), allow.cartesian = TRUE)
cf_pulp <- merge(cf_pulp, 
  cf_out[, .(area_code,com_code,year,cf_out=cf)],
  by = c("area_code", "com_code"), allow.cartesian = TRUE)
cf_pulp[, cf := (cf_in * cf_out)]
cf_pulp[, `:=`(unit = "m3p/tonne", cf_in = NULL, cf_out = NULL, type = NULL,
  area = regions$area[match(cf_pulp$area_code, regions$area_code)])]
cf[, year := NA]
cf <- rbind(cf[!item %in% cf_pulp$item], cf_pulp)

# Conversion factors for boards
cf_out <- cf_use[com_code %in% c("c08","c09")]
cf_in <- cf_use[com_code %in% source_use[type=="cf_board", source_code]]
cf_in[unit=="m3rw/m3p", `:=`(cf = 1 / cf, unit = "m3p/m3sw")]
cf_in[unit=="m3sw/tonne", `:=`(cf = 1 / cf, unit = "tonne/m3sw")]

cf_board <- merge(source_use[type=="cf_board"], 
  cf_in[, .(area_code, source_code = com_code, cf_in = cf)],
  by = c("source_code"), allow.cartesian = TRUE)
cf_board <- merge(cf_board, 
  cf_out[, .(area_code, com_code, year, cf_out = cf)],
  by = c("area_code", "com_code"), allow.cartesian = TRUE)
cf_board[, cf := (cf_in * cf_out)]
cf_board[, `:=`(unit = "m3p/m3p", cf_in = NULL, cf_out = NULL, type = NULL,
  area = regions$area[match(cf_board$area_code, regions$area_code)])]
cf_board[source_code =="c19", `:=`(unit = "tonne/m3p")]
cf <- rbind(cf[!item %in% cf_board$item], cf_board)

cf_codes <- list(sort(unique(fbs$area_code[fbs$area_code %in% cf$area_code])), sort(unique(cf$com_code)),
  sort(unique(cf$source_code)))

full_grid <- CJ(
  source_code = cf_codes[[3]],
  com_code = cf_codes[[2]],
  area_code = cf_codes[[1]]
)

cf_complete <- cf[full_grid, on = .(source_code, com_code, area_code)]


cat("\nStep 2: Calculate hypothetical inputs.\n")

# Create cf matrices for each country in each year
Cs_list <- list()
for(y in years){
  Cs <- lapply(cf_codes[[1]], function(x) {
    out <- data.table::dcast(cf_complete[(is.na(year) | year == y) & area_code == x], com_code ~ source_code, fill = 0,
                             fun.aggregate = na_sum, value.var = "cf")
    setkey(out, com_code)
    out <- as(out[, -1], "Matrix")
  })
  Cs <- lapply(Cs, `rownames<-`, cf_codes[[2]])
  names(Cs) <- cf_codes[[1]]
  Cs_list[[y]] <- Cs
}

# Get all relevant input and output data
cf_data <- fbs[area_code %in% cf_codes[[1]] &
  (com_code %in% cf_codes[[2]] | com_code %in% cf_codes[[3]]),
  .(year, area_code, com_code, production, processing)]
setkey(cf_data, year, area_code, com_code)
areas <- cf_codes[[1]]

# Production in processes
output <- cf_data[data.table(expand.grid(year = years,
  area_code = areas, com_code = cf_codes[[2]]))]
output[, `:=`(value = production, production = NULL, processing = NULL)]
dt_replace(output, is.na, 0, cols = "value")

# Processing of source items
input <- cf_data[data.table(expand.grid(year = years,
  area_code = areas, com_code = cf_codes[[3]]))]
input[, `:=`(value = processing, production = NULL, processing = NULL)]
dt_replace(input, is.na, 0, cols = "value")

# Prepare template to be filled - processing per process
results <- cf_data[data.table(expand.grid(year = years, area_code = areas,
  com_code = cf_codes[[3]], com_code_proc = cf_codes[[2]]))]
setkey(results, com_code, com_code_proc)
results[, `:=`(value = 0, production = NULL, processing = NULL)]

for(x in years) {
  cat(paste0("Calculating processing inputs for ", x, ".\n"))
  output_x <- output[year == x, ]
  input_x <- input[year == x, ]
  for(y in areas) {
    output_y <- output_x[area_code == y, value]
    input_y <- input_x[area_code == y, value]
    # Skip if no data is available
    if(all(output_y == 0) || all(input_y == 0)) {next}
    out <- split_cf(y = output_y, z = input_y,
      C = Cs_list[[x]][[as.character(y)]], cap = FALSE)
    if(length(out) == 1 && is.na(out)) {next}
    results[year == x & area_code == y &
      com_code_proc %in% out$com_code_proc, # com_code is always ordered
      value := out$value]
  }
}

results <- results[paste(com_code,com_code_proc) %in%
  paste(source_use$source_code, source_use$com_code)]
results[, `:=`(proc_code =
  source_use[match(results$com_code_proc, source_use$com_code), proc_code])]


cat("\nStep 3: Apply feedstock composition.\n")

# Estimate feedstock composition for pulp production
pulp <- fread("inst/pulp_feedstock_tidy.csv")
results <- merge(results, pulp[, .(area_code, proc_code, roundwood, chips)],
  by = c("area_code", "proc_code"), all.x = TRUE)

results[grepl("p11", proc_code), `:=`(roundwood = if_else(is.na(roundwood), 0.66, roundwood),
  chips = if_else(is.na(chips), 0.34, chips))]
results[grepl("p11", proc_code), `:=`(value = if_else(com_code %in% c("c01","c02"), value * roundwood, value))]
results[grepl("p11", proc_code), `:=`(value = if_else(com_code %in% c("c17"), value * chips, value))]
results[grepl("p11", proc_code), `:=`(value = if_else(com_code %in% c("c18"), value * 0, value))]

results[, `:=`(roundwood = NULL, chips = NULL)]

# Estimate feedstock composition for fibreboard and particle board production
results[proc_code %in% c("p08", "p09"),
        value := if_else(com_code %in% c("c01","c02"), value * 0.05, value * 0.475)]

# Particle board production for the year 2017 includes c19
# Read share of c19 ("recycled_fibre") as inputs for particle board production
wbp_recyc <- fread("inst/wbp_recyc_tidy.csv")
wbp_recyc <- wbp_recyc[, `:=`(recycled_fibre = as.double(recycled_fibre))]

# Estimate feedstock composition for particle board production
results <- merge(results, wbp_recyc[, .(area_code, proc_code, recycled_fibre)],
                 by = c("area_code", "proc_code"), all.x = TRUE)
results <- merge(results, regions[, .(area_code, continent)], by = "area_code", all.x = TRUE)
results[continent=="EUR", recycled_fibre := ifelse(is.na(recycled_fibre), wbp_recyc[area=="EUR", recycled_fibre], recycled_fibre)]
results[, continent := NULL]

results[proc_code %in% c("p09") & com_code == "c19", value := value / 0.475 * 
          if_else(is.na(recycled_fibre), 0, recycled_fibre) / 100]
results[proc_code %in% c("p09") & com_code == "c19" & value>0 & year == 2017]

# Downscale the other inputs (c01, c02, c17, c18)
results[, `:=`(primary = 100 - recycled_fibre)]
results[proc_code == "p09" & com_code != "c19" & year>= 2017 & !is.na(primary), `:=`(value = value*primary/100)]
results[, `:=`(recycled_fibre = NULL, primary = NULL)]
results[com_code == "c19" & year< 2017, `:=`(value = 0)]


cat("\nStep 4: Redistribute c/nc use according to availability.\n")

# Do this for c06 veneer, c07 plywood, c08 fibreboard, c09 particle board, c10 osb, c11 pulp
data <- merge(results[com_code %in% c("c01","c02"),], 
  source_use[, .(com_code=source_code, com_code_proc = com_code, type)], 
  by=c("com_code", "com_code_proc"))

# Sum per type, i.e. cf and cf_cnc
data <- data[, list(value = sum(value, na.rm = TRUE)), 
  by = c("com_code", "year", "area_code", "type")]
data <- as.data.table(spread(data, type, value))
data <- merge(data, fbs[, .(area_code, com_code, year, processing = na_sum(processing, bal_byprod, bal_prod))],
  by = c("area_code", "com_code", "year"))
data[, `:=`(rest = processing - cf, demand = na_sum(cf_board, cf_cnc, cf_pulp), cf = NULL)]
data[, `:=`(rest = ifelse(rest < 0, 0, rest))]

# Sum up remaining roundwood per country
data <- merge(data, data[, list(rest_total = na_sum(rest)), by = c("year", "area_code")],
  by = c("year", "area_code"))

data[, share := rest / rest_total]
data[, share := ifelse(!is.finite(share), 0, share)]

# Merge shares into results and apply to type 'cf_cnc'
results <- merge(results, data[, .(year, area_code, com_code, share)],
  by = c("year", "area_code", "com_code"), all.x = TRUE)
results <- merge(results, source_use[, .(com_code=source_code, com_code_proc = com_code, type)], 
  by=c("com_code", "com_code_proc"))
results[type!="cf" & com_code %in% c("c01","c02"), `:=`(value = round(value * share))]
results[, share := NULL]


cat("\nStep 5: Redistribute input use for pellets production.\n")

# Redistribute input use for pellets production
data <- results[type=="cf_pellets", .(com_code, year, area_code, value)]
data <- merge(data, fbs[, .(area_code, com_code, year, processing)],
  by = c("area_code", "com_code", "year"))
data <- merge(data, data[com_code=="c18", .(year, area_code, share = processing / value)],
  by = c("year", "area_code"), all.x = TRUE)
data[share > 1, share := 1]
data[com_code=="c18" & share < 1, value := processing]
data[!is.finite(share), share := 0]
data[com_code %in% c("c03","c17"), value := value * (1 - share)]

data <- merge(data, cf_pellets[, .(area_code, com_code = source_code, cf)],
  by = c("area_code", "com_code"))
data[, potential := processing / cf]
data <- merge(data, fbs[com_code=="c15", .(year, area_code, production)],
  by = c("year", "area_code"))
data <- merge(data, data[com_code=="c18", .(year, area_code, pellets_from_residues = value / cf)], 
  by = c("year", "area_code"), all.x = TRUE)
data[, demand := na_sum(production, - pellets_from_residues)]
data <- merge(data, data[com_code!="c18", list(potential_total = sum(potential, na.rm = TRUE)), 
  by = c("year", "area_code")], by = c("year", "area_code"), all.x = TRUE)

data[, share := potential / potential_total]
data[, use := round(demand * share * cf)]
data[com_code %in% c("c03","c17"), value := use]

# Replace pellets rows in results
results <- rbind(results[type != "cf_pellets"], 
  data[, .(com_code, com_code_proc = "c15", year, area_code, value, proc_code = "p15", type = "cf_pellets")])

rm(wbp_recyc)


cat("Step 6: Allocate black liquor use to pulp industry.\n")
black <- sup[com_code=="c20" & production != 0 & !is.na(production)]
black[, com_code_proc := paste0("c", substr(proc_code, 2, 4))]
black[, type := "cf"]
results <- rbindlist(list(results, black[, .(area_code, com_code, com_code_proc, proc_code, year, value = production, type)]), 
                     use.names = TRUE)


cat("Step 7: Allocate items going directly to a process.\n\t",
    paste0(unique(use[type %in% c("100%","cf_fill"), item]), collapse = "; "),
    ".\n", sep = "")

use <- merge(use,
             fbs[, .(area_code, area, year, com_code, item, processing)],
             by = c("area_code", "area", "year", "com_code", "item"), all.x = TRUE)
use[type %in% c("100%","cf_fill"), use := processing]
use[, processing := NULL]


# # Step 7: Carbon balancing -----------------------------------------------------------------------
# 
# cat("\nStep 7a: Do carbon balancing for sawmill, veneer and plywood production processes.\n")
# 
# cf_carbon <- fread("inst/cf_carbon_tidy.csv")
# cf_carbon <- rbind(cf_carbon[subcom_code %in% c("c01_1","c02_1"),], cf_carbon[! com_code %in% c("c01","c02"),])
# 
# # Select and convert carbon inflows
# carbon <- merge(results[proc_code %in% c("p04", "p05", "p06", "p07", "p15")], 
#                 cf_carbon[, .(area_code, com_code, carbon_content = cf)], 
#                 by = c("area_code","com_code"), all.x = TRUE)
# carbon[, carbon_value := value * carbon_content]
# carbon_in <- carbon[, list(cin = na_sum(carbon_value)), by = .(area_code, proc_code, year)]
# 
# # Select and convert carbon outflows
# carbon <- merge(sup[proc_code %in% c("p04", "p05", "p06", "p07", "p15")], 
#                 cf_carbon[, .(area_code, com_code, carbon_content = cf)], 
#                 by = c("area_code","com_code"), all.x = TRUE)
# carbon[, carbon_value := production * carbon_content]
# carbon_out <- carbon[, list(cout = na_sum(carbon_value)), by = .(area_code, proc_code, year)]
# 
# # Compare inflows and outflows
# carbon <- merge(carbon_in, carbon_out, by = c("area_code","proc_code","year"), all = TRUE)
# carbon[is.na(cout), cout := 0]
# carbon[, diff := 1 + ((cout - cin) / cin)]
# results <- merge(results, carbon[,.(area_code,proc_code,year,diff)], by = c("area_code","proc_code","year"), all.x = TRUE)
# 
# # Create balancing item "bal_C" out of the difference between inflows and outflows
# # negative numbers in bal_c mean inflows < outflows and value had to be increased
# # positive numbers in bal_c mean inflows > outflows and value had to be decreased
# results[!is.na(diff), bal_C := (value - (value * diff))]
# results[!is.na(diff), value := round(value * diff, 8)]
# 
# # Add to use (per item and process)
# use <- merge(use, results[, .(year, area_code, proc_code, com_code, value)],
#              by = c("year", "area_code", "proc_code", "com_code"), all = TRUE)
# use[!is.na(value), `:=`(use = value)]
# use[, value := NULL]
# 
# results[, diff := NULL]
# 
# 
# cat("\nStep 7b: Do carbon balancing for boards production processes.\n")
# 
# cf_carbon <- fread("inst/cf_carbon_tidy.csv")
# cf_carbon <- rbind(cf_carbon[subcom_code %in% c("c01_2","c02_2"),], cf_carbon[! com_code %in% c("c01","c02"),])
# 
# # Select and convert carbon inflows
# carbon <- merge(results[proc_code %in% c("p08", "p09", "p10")], 
#                 cf_carbon[, .(area_code, com_code, carbon_content = cf)], 
#                 by = c("area_code","com_code"), all.x = TRUE)
# carbon[, carbon_value := value * carbon_content]
# carbon_in <- carbon[, list(cin = na_sum(carbon_value)), by = .(area_code, proc_code, year)]
# 
# # Select and convert carbon outflows
# carbon <- merge(sup[proc_code %in% c("p08", "p09", "p10")], 
#                 cf_carbon[, .(area_code, com_code, carbon_content = cf)], 
#                 by = c("area_code","com_code"), all.x = TRUE)
# carbon[, carbon_value := production * carbon_content]
# carbon_out <- carbon[, list(cout = na_sum(carbon_value)), by = .(area_code, proc_code, year)]
# 
# # Compare inflows and outflows
# carbon <- merge(carbon_in, carbon_out, by = c("area_code","proc_code","year"), all = TRUE)
# carbon[is.na(cout), cout := 0]
# carbon[, diff := 1 + ((cout - cin) / cin)]
# results <- merge(results, carbon[,.(area_code,proc_code,year,diff)], 
#                  by = c("area_code","proc_code","year"), all.x = TRUE)
# 
# # Create balancing item bal_C and adjust
# # the numbers of this bal_C are always negative, because we positive bal_C are later treated as c18
# results[!is.na(diff) & proc_code %in% c("p08", "p09", "p10"), bal_C := (value - (value * diff))]
# results[!is.na(diff) & proc_code %in% c("p08", "p09", "p10"), value := round(value * diff, 8)]
# 
# # Allocate positive bal_C as c18
# results[proc_code %in% c("p08", "p09", "p10") & bal_C > 0, residues := bal_C]
# results[proc_code %in% c("p08", "p09", "p10") & bal_C > 0, bal_C := 0]
# residues <- results[!is.na(residues) & residues != 0]
# residues <- residues %>%
#   group_by(area_code,proc_code,year) %>%
#   summarize(residues = sum(residues, na.rm = TRUE)) %>%
#   ungroup()
# 
# # Prepare residues to be integrated into supply tables 
# sup_bal <- readRDS("data/sup_bal.rds")
# sup_rep <- readRDS("data/sup_reported.rds")
# 
# residues <- as.data.table(residues)
# residues[, `:=`(type = NA, production = NA, com_code = "c18")]
# residues[, `:=`(production = residues)]
# residues[, `:=`(residues = NULL)]
# residues[, `:=`(area = regions$area[match(residues$area_code, regions$area_code)],
#                 item = items$item[match(residues$com_code, items$com_code)],
#                 process = processes$process[match(residues$proc_code, processes$proc_code)])]
# residues <- residues[, .(com_code, item, area_code, area, year, proc_code, process, type, production)]
# 
# # Adjust residues production from unknown source pxy in sup_rep (reported supply)
# residues_boards <- residues %>%
#   group_by(area_code, year) %>%
#   summarize(residues_total = sum(production, na.rm = TRUE)) %>%
#   ungroup()
# sup_rep_pxy <- left_join(sup_rep[proc_code == "pxy" & com_code == "c18"], residues_boards)
# 
# rm(residues_boards)
# 
# # Update sup tables
# sup_rep_pxy <- sup_rep_pxy[!is.na(residues_total) & production > residues_total,
#                            production := production - residues_total]
# sup_rep_pxy[, `:=`(residues_total = NULL)]
# sup_rep <- sup_rep[proc_code != "pxy" | com_code != "c18"]
# sup_rep <- rbind(sup_rep, sup_rep_pxy)
# 
# sup_bal <- bind_rows(sup_bal, residues)
# 
# sup <- sup[proc_code != "pxy" | com_code != "c18"]
# sup <- bind_rows(sup, sup_rep_pxy, residues)
# 
# rm(residues, sup_rep_pxy)
# 
# # Add to use (per item and process)
# results[, `:=`(residues = NULL, diff = NULL)]
# bal_c <- results[!is.na(bal_C),
#                  .(area_code, proc_code, year, com_code, com_code_proc, value, bal_C)]
# results[, `:=`(bal_C = NULL)]
# 
# use <- merge(use, results[, .(year, area_code, proc_code, com_code, value)],
#              by = c("year", "area_code", "proc_code", "com_code"), all = TRUE)
# use[!is.na(value) & proc_code %in% c("p08", "p09", "p10"), `:=`(use = value)]
# use[, value := NULL]
# 
# 
# cat("\nStep 7c: Do carbon balancing for processes with losses, i.e. p13 and p16.\n")
# 
# # Select and convert carbon inflows
# carbon <- merge(results[proc_code %in% c("p13", "p16")], 
#                 cf_carbon[, .(area_code, com_code, carbon_content = cf)], 
#                 by = c("area_code","com_code"), all.x = TRUE)
# carbon[, carbon_value := value * carbon_content]
# carbon_in <- carbon[, list(cin = na_sum(carbon_value)), by = .(area_code, proc_code, year)]
# 
# # Select and convert carbon outflows
# carbon <- merge(sup[proc_code %in% c("p13", "p16")], 
#                 cf_carbon[, .(area_code, com_code, carbon_content = cf)], 
#                 by = c("area_code","com_code"), all.x = TRUE)
# carbon[, carbon_value := production * carbon_content]
# carbon_out <- carbon[, list(cout = na_sum(carbon_value)), by = .(area_code, proc_code, year)]
# 
# # Compare inflows and outflows and adjust
# carbon <- merge(carbon_in, carbon_out, by = c("area_code","proc_code","year"), all = TRUE)
# carbon[is.na(cout), cout := 0]
# carbon[, diff := 1 + ((cout - cin) / cin)]
# results <- merge(results, carbon[,.(area_code,proc_code,year,diff)], by = c("area_code","proc_code","year"), all.x = TRUE)
# 
# # Calculate losses and add to use
# results[!is.na(diff) & proc_code %in% c("p13", "p16"), losses := (value - (value * diff))]
# results[, diff := NULL]
# use <- merge(use, results[, .(year, area_code, proc_code, com_code, losses)],
#              by = c("year", "area_code", "proc_code", "com_code"), all = TRUE)
# 
# 
# cat("\nStep 7d: Do carbon balancing for p14 paper and paperboard production.\n")
# 
# # Select and convert carbon inflows
# carbon <- merge(use[proc_code == "p14"], 
#                 cf_carbon[, .(area_code, com_code, carbon_content = cf)], 
#                 by = c("area_code","com_code"), all.x = TRUE)
# carbon[, carbon_value := use * carbon_content]
# carbon_in <- carbon[, list(cin = na_sum(carbon_value)), by = .(area_code, proc_code, year)]
# 
# # Select and convert carbon outflows
# carbon <- merge(sup[proc_code == "p14"], 
#                 cf_carbon[, .(area_code, com_code, carbon_content = cf)], 
#                 by = c("area_code","com_code"), all.x = TRUE)
# carbon[, carbon_value := production * carbon_content]
# carbon_out <- carbon[, list(cout = na_sum(carbon_value)), by = .(area_code, proc_code, year)]
# 
# # Compare inflows and outflows
# carbon <- merge(carbon_in, carbon_out, by = c("area_code","proc_code","year"), all = TRUE)
# carbon[is.na(cout), cout := 0]
# carbon[, diff := 1 + ((cout - cin) / cin)]
# 
# results_p14 <- use[proc_code == "p14"]
# results_p14[, `:=`(value = use)]
# results_p14[, use := NULL]
# results_p14[, com_code_proc := "c14"]
# results <- rbind(results, results_p14, fill=TRUE)
# 
# rm(results_p14)
# 
# results <- merge(results, carbon[,.(area_code,proc_code,year,diff)], by = c("area_code","proc_code","year"), all.x = TRUE)
# 
# # Adjust depending on the type of case
# # "Case losses"
# results[diff > 0 & diff < 1 & proc_code == "p14", losses := (value - (value * diff))]
# losses <- results[losses > 0]
# # "Case input gap", create chem.pulp (to be replace with all available pulp types)
# results[diff > 1 & proc_code == "p14", input_gap := ((value * diff) - value)]
# 
# # Adjust diff in case inflows are NA but outflows > 0
# carbon <- carbon[is.na(diff) & is.na(cin) & cout>0, .(area_code, year, cout)]
# temp <- results[area_code %in% carbon[, area_code] & proc_code=="p14", ]
# temp <- merge(temp[, list(value = na_sum(value)), by = .(area_code, area, com_code, item)], 
#               cf_carbon[, .(area_code, com_code, carbon_content = cf)], 
#               by = c("area_code","com_code"), all.x = TRUE)
# temp[, carbon_value := value * carbon_content]
# temp <- temp %>% 
#   group_by(area_code) %>% 
#   mutate(share = carbon_value / sum(carbon_value)) %>% 
#   ungroup()
# temp <- merge(as.data.table(temp[, c("area_code", "area", "com_code", "item", "share")]),
#               carbon, by = "area_code", all = TRUE,
#               allow.cartesian = TRUE)
# temp[, value := cout * share]
# temp <- merge(temp, cf_carbon[, .(area_code, com_code, carbon_content = cf)], 
#               by = c("area_code","com_code"), all.x = TRUE)
# temp[, `:=`(value = value / carbon_content,
#             share = NULL, cout = NULL)]
# 
# # input_gap should be kept separated to later include to FBS & supply tables
# input_gap <- results[!is.na(input_gap) & input_gap != 0]
# results <- rbind(results, temp[,.(area_code, proc_code = "p14", year, com_code, com_code_proc = "c14", value = 0, 
#                                   type = NA, area, item, process = NA, diff= NA, losses = NA, input_gap = value)])
# 
# # Add to use (per item and process)
# results[, `:=`(input_gap = NULL, diff = NULL)]
# use <- merge(use, results[, .(year, area_code, proc_code, com_code, value)],
#              by = c("year", "area_code", "proc_code", "com_code"), all = TRUE)
# use[,`:=`(use = value)]
# use[, value := NULL]
# 
# rm(carbon_in, carbon_out, carbon, temp)


# Add results to use table------------------------------------------------------
results[, `:=`(item = items$item[match(results$com_code, items$com_code)],
               area = regions$area[match(results$area_code, regions$area_code)],
               process = processes$process[match(results$proc_code, processes$proc_code)])]
use <- merge(use, results[value != 0 & year %in% use$year, .(year, area_code, area, proc_code, process, com_code, item, value)],
             by = c("year", "area_code", "area", "proc_code", "process", "com_code", "item"), all = TRUE)
use[!is.na(value), `:=`(use = value)]
use[, value := NULL]
use <- use[!is.na(use) & use != 0]


# Update FBS and allocation of final demand------------------------------------------

cat("\nUpdate FBS and allocation of final demand\nStep 1: Update FBS.\n")

# Subtract use variable from fbs processing variable (per item) 
years <- unique(use$year)
fbs <- merge(fbs[!is.na(com_code) & year %in% years], 
             use[, list(use_use = na_sum(use)), by = c("area_code", "area", "year", "com_code", "item")],
             by = c("area_code", "area", "year", "com_code", "item"), all = TRUE)
fbs[, processing := na_sum(processing, -use_use)]
fbs[, use_use := NULL]


# fbs <- merge(fbs, bal_c)

# fbs <- merge(fbs, input_gap)

rm(cf, cf_codes, cf_data, areas, out, data, pulp, cf_board, cf_pellets, cf_pulp, cf_in, 
   cf_out, cf_use, results, Cs, Cs_list, input, output, input_x, output_x, input_y, output_y)


cat("\nStep 2: Allocate final demand.\n")

# Allocate energy use
fbs[, energy := 0]
fbs[com_code %in% c("c03","c15","c16","c17","c18","c19") & processing > 0,
    `:=`(energy = processing, processing = 0)]

# Allocate losses
#fbs <- merge(fbs, losses)


cat("\nStep 3: Calculate final balances.\n")

# Balance processing
fbs[, bal_processing := 0]
fbs[processing < 0, `:=`(bal_processing = -processing, processing = 0)]
fbs[, `:=`(domestic_supply = na_sum(domestic_supply, bal_processing), 
           supply = na_sum(supply, bal_processing),
           domestic_use = na_sum(domestic_use, bal_processing),
           use = na_sum(use, bal_processing))]

# Add supply from unknown sources (bal_processing)
# to supply_bal
sup_structure <- fread("inst/sup.csv")
sup_bal <- readRDS("data/sup_bal.rds")

sup_bal_proc <- merge(
  fbs[, .(area_code, area, year, com_code, item, production = bal_processing)],
  unique(sup_structure[com_code %in% unique(fbs$com_code),
                       .(proc_code = "pxy", process = "Unknown source", com_code, item, type = NA)]),
  by = c("com_code", "item"), all.x = TRUE)
sup_bal_proc <- sup_bal_proc[production != 0 & !is.na(production)]
sup_bal_proc <- sup_bal_proc[(year %in% years), ]

sup_bal <- bind_rows(sup_bal, sup_bal_proc)
sup_bal <- sup_bal[, list(production = na_sum(production)), 
                   by = c("area_code", "area", "year", "com_code", "item", "proc_code", "process", "type")]

sup <- bind_rows(sup, sup_bal_proc)
sup <- sup[, list(production = na_sum(production)), 
           by = c("area_code", "area", "year", "com_code", "item", "proc_code", "process", "type")]

# Check supply and use balances
sup_total <- merge(fbs[, .(area_code, com_code, year, 
                           fbs_prod = na_sum(production, bal_prod, bal_byprod, bal_processing),
                           fbs_sup = supply)],
                   sup[, list(sup_prod = na_sum(production)), 
                       by = c("area_code", "com_code", "year")],
                   by = c("area_code", "com_code", "year"), all = TRUE)
use_total <- merge(fbs[, .(area_code, com_code, year, 
                           fbs_use = processing, fbs_energy = energy)],
                   use[, list(use_use = na_sum(use)), 
                       by = c("area_code", "com_code", "year")],
                   by = c("area_code", "com_code", "year"), all = TRUE)
use_total[, total_use := na_sum(use_use, fbs_use, fbs_energy)]

totals <- merge(sup_total, use_total, all = TRUE)
totals <- totals[year %in% years]
totals[, `:=`(diff = na_sum(fbs_sup, -total_use))]
cat(paste("There are", totals[diff > 0, .N], "cases, where supply > use and", 
          totals[diff < 0, .N], "cases, where use > supply."))

# Remove unnecessary variables and rename material and energetic final use
totals[, `:=`(material_use = fbs_use, energy_use = fbs_energy)]
totals[, `:=`(fbs_prod = NULL, fbs_sup = NULL, sup_prod = NULL, diff = NULL, 
              fbs_use = NULL, use_use = NULL, total_use = NULL, fbs_energy = NULL)]

# Tidy
totals[, area := regions$area[match(totals$area_code, regions$area_code)]]
totals[area_code==999, area := "RoW"]
totals[, item := items$item[match(totals$com_code, items$com_code)]]


# Re-arrange variables
use <- use[, c("year", "area_code", "area", "com_code", "item",
               "proc_code", "process", "use")]
use_fd <- totals[, c("year", "area_code", "area", "com_code", "item",
                     "material_use", "energy_use")]
sup <- sup[, c("year", "area_code", "area", "com_code", "item",
               "proc_code", "process", "production")]


# Store results ------------------------------------------------------

saveRDS(fbs, "data/fbs_final.rds")
saveRDS(use, "data/use_final.rds")
saveRDS(use_fd, "data/use_fd_final.rds")
saveRDS(sup_bal, "data/sup_bal_final.rds")
# saveRDS(sup_rep, "data/sup_reported_final.rds")
saveRDS(sup, "data/sup_final.rds")

