library("data.table")
source("R/01_tidy_functions.R")
source("R/00_prep_functions.R")

regions <- fread("inst/regions_full.csv")
regions <- regions[, .(
  area_code = code,
  area = name,
  iso3c = iso3c,
  continent = continent,
  baci_code = baci,
  EU = as.logical(EU27),      # convert logical or factor to logical
  forbio = as.logical(current) # assuming 'current' corresponds to 'forbio'
)]
items_fao <- fread("inst/items_fao.csv")
subproducts <- fread("inst/subproducts.csv")

# Colnames ----------------------------------------------------------------

rename <- c(
  "Area Code" = "area_code",
  "AreaCode" = "area_code",
  "Area" = "area",
  "AreaName" = "area",
  "Item Code" = "item_code",
  "ItemCode" = "item_code",
  "Item" = "item",
  "ItemName" = "item",
  # "Element Code" = "element_code",
  "Element" = "element",
  "ElementName" = "element",
  # "Year Code" = "year_code",
  "Year" = "year",
  "Unit" = "unit",
  # "Flag" = "flag",
  "Value" = "value",
  "Reporter Country Code" = "reporter_code",
  "Reporter Countries" = "reporter",
  "Partner Country Code" = "partner_code",
  "Partner Countries" = "partner",
  # After casting
  "Production" = "production",
  "Import Quantity" = "imports",
  "Export Quantity" = "exports",
  "Import quantity" = "imports",
  "Export quantity" = "exports",
  "Domestic supply quantity" = "total_supply",
  "Losses" = "losses",
  "Food supply quantity (tonnes)" = "food",
  "Stock Variation" = "stock_withdrawal",
  "Feed" = "feed",
  "Seed" = "seed",
  "Other uses" = "other",
  "Processing" = "processing",
  # Units
  # "1000 US$" = "k_usd",
  # "1000 Head" = "k_capita",
  "Head" = "head",
  "tonnes" = "tonnes",
  "Export" = "exports",
  "Import" = "imports",
  # Fish
  "COUNTRY" = "country",
  # "AREA" = "water_area",
  "SOURCE" = "source_code",
  "SPECIES" = "species",
  "YEAR" = "year",
  "UNIT" = "unit",
  "QUANTITY" = "value"
)


# Forestry ----------------------------------------------------------------

cat("\nTidying forestry.\n")

# Production
fore_prod <- readRDS("input/fore_prod.rds")

fore_prod <- dt_rename(fore_prod, rename, drop = TRUE)

# Country / Area adjustments
fore_prod <- area_kick(fore_prod, code = 351, pattern = "China", groups = TRUE)
fore_prod <- area_kick(fore_prod, code = 30, pattern = "Antarctica")
fore_prod <- area_merge(fore_prod, orig = 62, dest = 238, pattern = "Ethiopia")
fore_prod <- area_merge(fore_prod, orig = 206, dest = 276, pattern = "Sudan")
fore_prod <- area_fix(fore_prod, regions)

# merge mechanical and semi-chemical wood pulp
msc_pulp <- fore_prod[item_code %in% c(1654, 1655), list(value = na_sum(value)), 
  by = c("area_code", "area", "element", "year", "unit")]
msc_pulp[, `:=`(item_code = 1685, item = "Mechanical and semi-chemical wood pulp")]
fore_prod <- rbind(fore_prod, msc_pulp)

# Cut down to certain products
fore_prod <- dt_filter(fore_prod, item_code %in% items_fao$fao_code | item_code %in% subproducts$item_code)
fore_prod <- dt_filter(fore_prod, value >= 0)

# Recode "1000 USD" to "usd"
fore_prod[unit == "1000 USD", `:=`(value = value * 1000, unit = "usd")]



# Fill gaps in import and export data ------------------------------------------------------------------------

setDT(fore_prod)

# Keep only trade rows for price + imputation
trade <- fore_prod[element %in% c(
  "Import quantity", "Import value",
  "Export quantity", "Export value"
)]

# Derive trade group and type
trade[, trade_group := ifelse(grepl("Import", element), "Import", "Export")]
trade[, type := ifelse(grepl("quantity", element), "qty", "val")]

# ---- 1. Identify all expected rows ----
scope <- unique(trade[, .(area_code, area, item_code, item, year, trade_group)])

expected <- rbind(
  scope[, .(area_code, area, item_code, item, year, trade_group,
            type = "qty", element = paste(trade_group, "quantity"))],
  scope[, .(area_code, area, item_code, item, year, trade_group,
            type = "val", element = paste(trade_group, "value"))]
)

# Add missing records
trade <- merge(expected, trade,
               by = c("area_code","area","item_code","item","year",
                      "trade_group","type","element"),
               all.x = TRUE)

# Merge the correct quantity unit (m3 or t) from the items_fao data frame
trade <- merge(trade, unique(items_fao[, .(item = fao_item, correct_unit = unit)]),
               by = "item", all.x = TRUE)

# Assign proper units for all NA rows
trade[is.na(unit) & type == "val", unit := "usd"]
trade[is.na(unit) & type == "qty", unit := correct_unit]

# Remove temporary unit column
trade[, correct_unit := NULL]

# ---- 2. Wide format (fast imputation) ----
wide <- dcast(trade,
              area_code + area + item_code + item + year + trade_group ~ type,
              value.var = "value",
              fun.aggregate = sum,
              fill = NA_real_)

# ---- 3. Compute Weighted Avg Price per (item, year, trade_group) ----
valid <- wide[qty > 0 & val > 0,
              .(total_qty = sum(qty), total_val = sum(val)),
              by = .(item_code, year, trade_group)]
valid[, avg_price := total_val / total_qty]

wide <- merge(wide, valid[, .(item_code, year, trade_group, avg_price)],
              by = c("item_code","year","trade_group"),
              all.x = TRUE)

# ---- 4. Impute Missing Trade Values ----
wide[is.na(qty) & !is.na(val) & val > 0, qty := round(val / avg_price)]
wide[is.na(val) & !is.na(qty) & qty > 0, val := round(qty * avg_price)]

# ---- 5. Return to Long Format ----
imp_trade <- melt(wide,
                  id.vars = c("area_code","area","item_code","item","year","trade_group","avg_price"),
                  measure.vars = c("qty","val"),
                  variable.name = "type",
                  value.name = "value")

# Merge the correct quantity unit (m3 or t) from the items_fao data frame
imp_trade <- merge(imp_trade, unique(trade[unit != "usd", .(item, unit)]),
                   by = "item", all.x = TRUE)

# Assign proper units for all NA rows
imp_trade[type == "val", unit := "usd"]

imp_trade[, element := paste(
  trade_group,
  ifelse(type == "qty", "quantity", "value")
)]
imp_trade[, element := trimws(element)]  # Ensure no double space
imp_trade[, c("type", "avg_price") := NULL]

# ---- 6. Merge Imputed Trade Back with Production ----
# Keep only production + quantities and pivot to wide format
fore_prod <- rbind(fore_prod[element == "Production"], imp_trade, fill = TRUE)

fore_prod <- dcast(
  fore_prod[element %in% c("Production", "Import quantity", "Export quantity")],
  area_code + area + item_code + item + year + unit ~ element,
  value.var = "value",
  fun.aggregate = sum,
  fill = NA_real_
)

# Rename output columns
fore_prod <- dt_rename(fore_prod, rename, drop = FALSE)
# setnames(fore_prod,
#          old = c("Production", "Import quantity", "Export quantity"),
#          new = c("production", "imports", "exports"))

# Replace NA with 0
fore_prod[is.na(imports), imports := 0]
fore_prod[is.na(exports), exports := 0]
fore_prod[is.na(production), production := 0]
fore_prod <- fore_prod[(imports + exports + production) > 0]


# Convert FAO items to FORBIO products ------------------------------------------------
fore_prod[, com_code := items_fao$com_code[match(fore_prod$item_code, items_fao$fao_code)]]
fore_prod[, forbio := TRUE]
fore_prod[is.na(com_code), forbio := FALSE]
fore_prod[is.na(com_code), com_code := subproducts$com_code[match(fore_prod[is.na(com_code), item_code], subproducts$item_code)]]

# Aggregate the trade and production metrics by the defined groups
fore_prod <- fore_prod[, .(
  exports = sum(exports, na.rm = TRUE),
  imports = sum(imports, na.rm = TRUE),
  production = sum(production, na.rm = TRUE)
), by = c("area_code", "area", "com_code", "item_code", "item", "year", "unit", "forbio")]

setorder(fore_prod, area_code, com_code, year)

# Store
saveRDS(fore_prod, "input/fore_prod_tidy.rds")
rm(fore_prod, msc_pulp, wide, valid, trade, scope, imp_trade, expected)




# Trade  ---------------------------------- ----------------------------------
fore_trad <- readRDS("input/fore_trad.rds")
items_trade <- fread("inst/items_trade.csv")

fore_trad <- dt_rename(fore_trad, rename)

# remove 252 Unspecified Area and 254 Others (adjustment)
fore_trad <- fore_trad[!partner_code %in% c(252,254),]

# Country / Area adjustments
for(col in c("reporter_code", "partner_code")) {
  fore_trad <- area_kick(fore_trad, code = 30, pattern = "Antarctica", col = col)
  fore_trad <- area_merge(fore_trad, orig = 351, dest = 41, pattern = "China", col = col)
  fore_trad <- area_merge(fore_trad, orig = 62, dest = 238, pattern = "Ethiopia", col = col)
  fore_trad <- area_merge(fore_trad, orig = 206, dest = 276, pattern = "Sudan", col = col)
  fore_trad <- area_fix(fore_trad, regions, col = col)
}

# Cut down to certain products
fore_trad <- dt_filter(fore_trad, item_code %in% items_trade$trade_code)

# Recode "1000 US$" to "usd"
fore_trad[unit == "1000 USD", `:=`(value = value * 1000, unit = "usd")]

fore_trad[, imex := factor(gsub("^(Import|Export) (.*)$", "\\1", element))]

cat("Aggregating forestry trade items to the level of forestry production.\n")
item_match <- match(fore_trad[["item_code"]], items_trade[["trade_code"]])
fore_trad[, `:=`(item_code = items_trade$item_code[item_match],
  item = items_trade$item[item_match])]
fore_trad <- fore_trad[, list(value = na_sum(value)),
  by = .(reporter_code, reporter, partner_code, partner,
    item_code, item, year, imex, unit)]
cat("Aggregation from", length(item_match), "to",
  nrow(fore_trad), "observations.\n")

# Store
saveRDS(fore_trad, "input/fore_trad_tidy.rds")



# Energy use in agriculture -----------------------------------------------

#get files from FAO
# file <- c("Emissions_Agriculture_Energy_E_All_Data_(Normalized).zip")
# fa_dl(file = file, path = "./input/", link = "https://bulks-faostat.fao.org/production/")
# fa_extract(path_in = "./input/", file = file, path_out="./input/", name = names(file))
engy_emissions <- readRDS("input/engy_emissions.rds")

#clean up
engy_emissions <- dt_rename(engy_emissions, rename = rename, drop = TRUE)
engy_emissions <- engy_emissions[year %in% years, ]
# TODO: are these mappings (taken from forestry) adequate?
engy_emissions <- area_kick(engy_emissions, code = 351, pattern = "China", groups = TRUE)
engy_emissions <- area_kick(engy_emissions, code = 30, pattern = "Antarctica")
engy_emissions <- area_merge(engy_emissions, orig = 62, dest = 238, pattern = "Ethiopia")
engy_emissions <- area_merge(engy_emissions, orig = 206, dest = 276, pattern = "Sudan")
engy_emissions <- area_fix(engy_emissions, regions)
setDT(engy_emissions)
engy_emissions[, iso3c := regions$iso3c[match(area, regions$area)]]


# aggregate countries not in fabio to RoW
engy_emissions[is.na(iso3c), `:=` (iso3c = "ROW", area = "RoW", area_code = 999)]
engy_emissions <- engy_emissions[, .(area = unique(area), unit = unique(unit),
                                     item_code = unique(item_code),
                                     value = sum(value, na.rm = TRUE)), 
                                 by = .(iso3c, item, year, element)]

# save
saveRDS(engy_emissions, "data/tidy/energy_emissions_tidy.rds")
