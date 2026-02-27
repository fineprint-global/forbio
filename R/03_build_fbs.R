
library("data.table")
library("Matrix")
source("R/01_tidy_functions.R")

regions <- fread("inst/regions.csv")
items <- fread("inst/items.csv")


# Forestry commodity balances ------------------------------------------------------

cat("\nBuilding forestry commodity balances.\n")

fore <- readRDS("input/fore_prod_tidy.rds")
fore <- fore[forbio==TRUE]
fore <- fore[, forbio := NULL]
btd <- readRDS("input/btd_tidy.rds")

# Estimate black liquor production
# from chemical wood pulp production, sulphate
data1 <- fore[grepl("sulphate", item), .(area_code, area, year, unit, production)]
data1 <- data1[, list(production = sum(production, na.rm = TRUE)), by = c("area_code", "area", "year", "unit")]
# 1.5 tonnes of 'black liquor solids' per 1 air-dried tonne of sulphate pulp (FAO/ITTO/UNECE 2020)
data1[, `:=`(item = "Black liquor", item_code = 9999, com_code = "c20", imports = 0, exports = 0, production = production * 1.5)]
# from dissolving wood pulp production
data2 <- fore[grepl("Dissolving", item), .(area_code, area, year, unit, production)]
data2 <- data2[, list(production = sum(production, na.rm = TRUE)), by = c("area_code", "area", "year", "unit")]
# 1.75 tonnes of 'black liquor solids' per dissolving wood pulp (based on Clay 2008)
data2[, `:=`(item = "Black liquor", item_code = 9999, com_code = "c20", imports = 0, exports = 0, production = production * 1.75)]

# Merge two lists
data <- merge(data1, data2, by = c("area_code", "area", "year", "unit", "com_code", "item", "item_code", "imports", "exports"), all = TRUE)
data <- data[,`:=`(production = na_sum(production.x, production.y))]
data <- data[,`:=`(production.x = NULL, production.y = NULL)]

fore <- rbind(fore[!grepl("sulphate", item)], data)
fore[, `:=`(item = items$item[match(fore$com_code, items$com_code)],
            item_code = NULL)]

# Remove outliers
fore[area_code==108 & com_code=="c02" & year %in% 2000:2001, exports := 0]


# Create RoW --------------------------------------------------------------

fore <- replace_RoW(fore, codes = regions[forbio == TRUE, area_code])
fore <- fore[, lapply(.SD, na_sum),
  by = c("area_code", "area", "com_code", "item", "year", "unit")]

# Aggregate RoW countries in BTD
btd <- replace_RoW(btd, cols = c("from_code", "to_code"),
  codes = c(regions[forbio == TRUE, area_code]))
btd <- btd[, lapply(.SD, na_sum), by = c("from_code", "from",
  "to_code", "to", "com_code", "item", "unit", "year")]


# Save --------------------------------------------------------------------

saveRDS(fore, "data/fbs.rds")
saveRDS(btd, "data/btd.rds")
