
library("data.table")
source("R/01_tidy_functions.R")

regions <- fread("inst/regions_baci.csv")
items <- fread("inst/items.csv")
cf <- fread("inst/cf_btd_tidy.csv")


# Colnames ----------------------------------------------------------------

rename <- c(
  "t" = "year",
  "k" = "item_code",
  "i" = "exporter",
  "j" = "importer",
  "v" = "1000 USD",
  "q" = "qty"
)


# BACI --------------------------------------------------------------------

cat("\nTidying BACI.\n")

baci <- readRDS("input/baci_sel.rds")

# gap filling
baci <- fill_missing_q(baci)

# rename columns
baci <- dt_rename(baci, rename, drop = FALSE)

# change Fmr Sudan to Sudan
baci[importer == 736, importer := 729]
baci[exporter == 736, exporter := 729]

# Country concordance
importer_match <- match(baci[["importer"]], regions[["baci_code"]])
exporter_match <- match(baci[["exporter"]], regions[["baci_code"]])

baci[, `:=`(importer = regions$area[importer_match],
  importer_code = regions$area_code[importer_match],
  exporter = regions$area[exporter_match],
  exporter_code = regions$area_code[exporter_match])]

baci <- dt_filter(baci, !is.na(importer_code) & !is.na(exporter_code))

# Convert from 1000 USD to usd
baci[, `:=`(usd = `1000 USD` * 1000, `1000 USD` = NULL)]

# Convert tonnes to m3 for some products
baci <- merge(baci, cf[, .(exporter_code = area_code, com_code, cf)], by = c("exporter_code", "com_code"), all.x = TRUE)
baci[!is.na(cf), qty := round(qty * cf, 1)]
baci[, cf := NULL]

# Introduce unit variable
baci <- melt(baci, measure.vars = c("usd", "qty"),
  variable.name = "unit", variable.factor = FALSE)
baci <- merge(baci, unique(items[, .(com_code, unit_fao = unit)]), by = "com_code", all.x = TRUE)
baci[unit == "qty", unit := unit_fao]
baci[, unit_fao := NULL]

# Store
saveRDS(baci, "input/baci_tidy.rds")
rm(baci, importer_match, exporter_match)
