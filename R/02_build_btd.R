
library("data.table")
library(tidyverse)
source("R/01_tidy_functions.R")

regions <- fread("inst/regions.csv")
items <- fread("inst/items_fao.csv")


# BTD ---------------------------------------------------------------------

cat("\nBuilding full BTD.\n")

btd <- readRDS("input/fore_trad_tidy.rds")
btd <- btd[unit != "usd"]

# Change from reporting & partner country to receiving & supplying country
btd[, `:=`(from = ifelse(imex == "Import", partner, reporter),
           from_code = ifelse(imex == "Import", partner_code, reporter_code),
           to = ifelse(imex == "Import", reporter, partner),
           to_code = ifelse(imex == "Import", reporter_code, partner_code),
           reporter = NULL, reporter_code = NULL,
           partner = NULL, partner_code = NULL)]

# Give preference to export flows over import flows
btd <- flow_pref(btd, pref = "Export")
btd[, imex := NULL]

# Exclude intra-regional trade flows
btd <- dt_filter(btd, from_code != to_code)

btd <- merge(btd, items[, .(com_code, item_code = fao_code)],
             by = "item_code", all.x = TRUE)
btd[, item_code := NULL]

# Aggregate values
btd <- btd[, .(value = na_sum(value)), list(from_code, from, to_code, to, com_code, item, unit, year)]


# BACI -----------------------------------------------------------------

cat("\nAdding baci trade data.\n")

baci <- readRDS("input/baci_tidy.rds")
baci <- baci[unit != "usd"]

baci <- rename(baci, from = exporter, from_code = exporter_code, to = importer, to_code = importer_code)

# Exclude intra-regional trade flows
baci <- dt_filter(baci, from != to)

# Convert into wood content
baci[, value := round(value * wood_content / 100, 1)]
baci[, wood_content := NULL]

# Aggregate values
baci <- baci[, .(value = na_sum(value)), list(from_code, from, to_code, to, com_code, item, unit, year)]


# Merge -------------------------------------------------------------------

btd <- merge(btd, baci, by = c("from_code", "from", "to_code", "to", "com_code", "item", "year", "unit"), 
             all = TRUE, suffixes = c("_fao", "_baci")) # including suffixes renames 'value' to 'value_fao' and 'value_baci'


# Remove outliers ---------------------------------------------------------

btd[from_code==33  & com_code=="c02" & to_code==231 & year %in% 2004, value_fao := value_fao/1000]
btd[from_code==156 & com_code=="c02" & to_code==10  & year %in% 2004, value_fao := value_fao/1000000]
btd[from_code==10  & com_code=="c02" & to_code==41  & year %in% 2004, value_fao := value_fao/1000]
btd[from_code==10  & com_code=="c02" & to_code==156 & year %in% 2004, value_fao := value_fao/1000]
btd[from_code==202 & com_code=="c02" & to_code==237 & year %in% 2004, value_fao := value_fao/1000]

btd[from_code==131 & com_code=="c04" & to_code==249 & year %in% 2004, value_fao := value_fao/1000]
btd[from_code==162 & com_code=="c04" & to_code==249 & year %in% 2004, value_fao := value_fao/1000]
btd[from_code==194 & com_code=="c04" & to_code==249 & year %in% 2004, value_fao := value_fao/1000]
btd[from_code==200 & com_code=="c04" & to_code==249 & year %in% 2004, value_fao := value_fao/1000]

btd[from_code==276 & com_code=="c05" & to_code==249 & year %in% 2004, value_fao := value_fao/1000]
btd[from_code==225 & com_code=="c05" & to_code==249 & year %in% 2004, value_fao := value_fao/1000]
btd[from_code==210 & com_code=="c05" & to_code==249 & year %in% 2004, value_fao := value_fao/1000]
btd[from_code==200 & com_code=="c05" & to_code==249 & year %in% 2004, value_fao := value_fao/1000]
btd[from_code==194 & com_code=="c05" & to_code==249 & year %in% 2004, value_fao := value_fao/1000]
btd[from_code==100 & com_code=="c05" & to_code==249 & year %in% 2004, value_fao := value_fao/1000]
btd[from_code==11  & com_code=="c05" & to_code==249 & year %in% 2004, value_fao := value_fao/1000]
btd[from_code==40  & com_code=="c05" & to_code==249 & year %in% 2004, value_fao := value_fao/1000]

btd[from_code==138 & com_code=="c14" & to_code==231 & year %in% 2004, value_baci := value_baci/100]
btd[from_code==200 & com_code=="c14" & to_code==216 & year %in% 2004, value_fao := value_fao/1000]
btd[from_code==200 & com_code=="c14" & to_code==116 & year %in% 2004, value_fao := value_fao/1000]
btd[from_code==200 & com_code=="c14" & to_code==237 & year %in% 2004, value_fao := value_fao/1000]
btd[from_code==200 & com_code=="c14" & to_code==131 & year %in% 2004, value_fao := value_fao/1000]
btd[from_code==131 & com_code=="c14" & to_code==10  & year %in% 2004, value_fao := value_fao/1000]
btd[from_code==121 & com_code=="c14" & to_code==10  & year %in% 2004, value_fao := value_fao/1000000]
btd[from_code==202 & com_code=="c14" & to_code==105 & year %in% 2004, value_fao := value_fao/1000]

btd[from_code==156 & com_code=="c17" & to_code==110 & year %in% 2004, value_fao := value_fao/1000]


# Use max values ---------------------------------------------------------

btd[, value_max := pmax(value_baci, value_fao, na.rm = TRUE)]



# Store -------------------------------------------------------------------

saveRDS(btd, "input/btd_tidy.rds")
