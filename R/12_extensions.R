library("data.table")
library("tidyverse")
library("Matrix")
library("zoo")
source("R/01_tidy_functions.R")

regions <- fread("inst/regions.csv")
regions <- regions[forbio==TRUE]
items <- fread("inst/items.csv")[1:23]


################################################################################
#------------------------------- DATA WRANGLING -------------------------------#
################################################################################

# Land use ---------------------------------------------------------------------
# get bulk data from https://fra-data.fao.org/assessments/fra/2025/WO/data-download/
forestArea <- read_csv("input/FRA_Years_variables/1a_forestArea_2026-07-17.csv")
plantedForest <- read_csv("input/FRA_Years_variables/1b_plantedForest_2026-07-17.csv")
prim_biodiv <- read_csv("input/FRA_Years_variables/3a_prim_biodiv_2026-07-17.csv")

relevant_cols <- c("iso3", "name", "1990", "2000", "2010", "2015", "2020", "2025")

forestArea <- forestArea[, relevant_cols]
plantedForest <- plantedForest[, relevant_cols]
prim_biodiv <- prim_biodiv[, relevant_cols]

forestArea <- forestArea %>%
  pivot_longer(
    cols = -c(iso3, name),
    names_to = "year",
    values_to = "1a_forestArea"
  )
plantedForest <- plantedForest %>%
  pivot_longer(
    cols = -c(iso3, name),
    names_to = "year",
    values_to = "1b_plantedForest"
  )
prim_biodiv <- prim_biodiv %>%
  pivot_longer(
    cols = -c(iso3, name),
    names_to = "year",
    values_to = "3a_prim_biodiv"
  )

forestry_df <- merge(forestArea, plantedForest, by = c("iso3", "name", "year"))
forestry_df <- merge(forestry_df, prim_biodiv, by = c("iso3", "name", "year"))

# interpolate years
forestry_df <- forestry_df %>%
  mutate(year = as.numeric(year)) %>%
  complete(
    nesting(iso3, name),
    year = 1990:2025
  ) %>%
  group_by(iso3) %>%
  mutate(
    # Mark original data points
    flag = case_when(
      !is.na(`1a_forestArea`) ~ "FRA data",
      TRUE ~ NA_character_
    ),
    # Perform interpolation
    `1a_forestArea` = na.approx(`1a_forestArea`, year, na.rm = FALSE),
    `1b_plantedForest` = na.approx(`1b_plantedForest`, year, na.rm = FALSE),
    `3a_prim_biodiv` = na.approx(`3a_prim_biodiv`, year, na.rm = FALSE),
    # Update flag for interpolated values
    flag = ifelse(is.na(flag), "Linear interpolation", flag)
  ) %>%
  ungroup() %>%
  filter(year >= 1990 & year <= 2024)

# estimate forestry area
# Formula: forestry_df <- min((forestArea - prim_biodiv), plantedForest)
forestry_df <- forestry_df %>%
  mutate(
    forestry_area = if_else(
      is.na(`1b_plantedForest`) | `1b_plantedForest` == 0, 
      coalesce(`1a_forestArea`, 0) - coalesce(`3a_prim_biodiv`, 0), # forestArea - prim_biodiv; treats NA as 0
      pmin(
        coalesce(`1a_forestArea`, 0) - coalesce(`3a_prim_biodiv`, 0), # forestArea - prim_biodiv; treats NA as 0
        `1b_plantedForest`,
        na.rm = TRUE
      )
    )
  )

# converting 1000 ha to ha
forestry_df$forestry_area <- forestry_df$forestry_area * 1000




################################################################################
#---------------------------------- Emissions ---------------------------------#
################################################################################


# get total on-farm energy use from FAO
energy_emissions_FAO <- readRDS("data/tidy/energy_emissions_tidy.rds")
energy_emissions_FAO <- energy_emissions_FAO[element != "Energy use in agriculture" & 
                                               item == "Total Energy"]

# convert from kt to t
energy_emissions_FAO[, `:=` (value = value * 1000, unit = "tonnes")]

# widen by emission type
cols <- c("Emissions (CO2)" = "co2_energy_area_total",
          "Emissions (CH4)" = "ch4_energy_area_total",
          "Emissions (N2O)" = "n2o_energy_area_total")
energy_emissions_FAO[, colname := cols[element]]

energy_emissions_FAO <- dcast(energy_emissions_FAO, iso3c + year ~ colname, value.var = "value")

energy_emissions_FAO <- merge(regions, energy_emissions_FAO, by = "iso3c", all.x = T, sort = F)


# get Gloria emissions data (prepared in 00_8_gloria_intensity.R) to compute share of forestry from agriculture emissions, which needs to be substracted
gloria_satellite_e <- readRDS("data/tidy/gloria_satellite_e.rds")
gloria_satellite_e <- gloria_satellite_e[year %in% years]

# use OECD or EDGAR for calculations
gloria_satellite_e$gloria_e <- gloria_satellite_e$`'co2_excl_short_cycle_org_c_total_EDGAR_consistent'`

# compute shares of each of the 23 Gloria sectors of emissions within a year and Fabio regions (XEU, XUS etc gloria regions will all get the same shares; a technological assumption)
gloria_satellite_e[, total_e_region_year := sum(gloria_e, na.rm = TRUE), 
                   by = .(gloria_region_code, year)]
gloria_satellite_e[, emission_share := gloria_e / total_e_region_year]


# apply ROW shares to data where there are no emissions availible
row_shares <- gloria_satellite_e[, 
                                 .(emission_share = sum(gloria_e, na.rm = TRUE)), 
                                 by = .(year, gloria_sector_code)
]

# Normalize to sum to 1 within each year
row_shares[, row_share := emission_share / sum(emission_share, na.rm = TRUE), 
           by = year]

# Verify it sums to 1
row_shares[, sum(emission_share), by = year]

# Assign ROW shares to countries with no emissions data
gloria_satellite_e[is.na(emission_share),
                   emission_share := row_shares[.SD,
                                                on = c("year", "gloria_sector_code"),
                                                x.row_share]]

# Verify each year has all countries now
gloria_satellite_e[, sum(emission_share), by = year]

# this step splits out forestry emissions from the agriculture sector
forestry_shares <- gloria_satellite_e[, .(
  forestry_share = sum(emission_share[gloria_sector_code == 21]),
  other_share = sum(emission_share[gloria_sector_code != 21])
), by = .(gloria_region_code, year)]

# prepare to apply shares of forestry versus other sectors to FAO emissions totals
energy_emissions_FAO <- energy_emissions_FAO[
  forestry_shares,
  on = .(iso3c = gloria_region_code, year),
  nomatch = 0]

# calculate the parts of the total assigned to forestry and agriculture (incl. fishery) respectively
energy_emissions_FAO <- rbindlist(list(
  energy_emissions_FAO[, .(iso3c,
                           year,
                           sector = "Forestry", # for Forbio
                           ch4_energy_area_total = ch4_energy_area_total * forestry_share,
                           co2_energy_area_total = co2_energy_area_total * forestry_share,
                           n2o_energy_area_total = n2o_energy_area_total * forestry_share )],
  energy_emissions_FAO[, .(iso3c,
                           year,
                           sector = "Agriculture/fish",
                           ch4_energy_area_total = ch4_energy_area_total * other_share,
                           co2_energy_area_total = co2_energy_area_total * other_share,
                           n2o_energy_area_total = n2o_energy_area_total * other_share)]
))

# Sort the result to original column order
setorder(energy_emissions_FAO, iso3c, year, sector)

# Keep only forestry part
energy_emissions_FAO <- energy_emissions_FAO[sector == "Forestry"]


# load production data
fbs <- readRDS("data/fbs_trade_bal.rds")
fbs <- merge(regions[, -c("area", "continent", "forbio", "baci_code")], fbs, by = c("area_code"), all = T)
fbs <- fbs[item %in% c("Industrial roundwood, coniferous", "Industrial roundwood, non-coniferous", "Wood fuel")]
fbs <- fbs[, c("area_code", "year", "item", "com_code", "production")]

fbs <- fbs %>% complete(area_code, year, nesting(item, com_code))
fbs$production <- replace_na(fbs$production, 0)

# Filter items
items_filter <- items[item %in% c("Industrial roundwood, coniferous",
                                  "Industrial roundwood, non-coniferous",
                                  "Wood fuel"),
                      .(item, com_code)]

# build structure of result DF
regions_years_items <- CJ(
  area_code = regions$area_code,
  year      = years,
  com_code  = items_filter$com_code,
  unique    = TRUE
)

regions_years_items <- regions[regions_years_items, on = "area_code"]

# merge values to the structure DF
result <- merge(regions_years_items, forestry_df, by.x = c("iso3c", "year"), by.y = c("iso3", "year"), all.x = T, sort = F)

result <- merge(result, energy_emissions_FAO, by = c("iso3c", "year"), all.x = T, sort = F)

result <- merge(result, fbs, by = c("area_code", "year", "com_code"), all.x = T)


# calulate intensity

# calculate GWP (co2e)
gwp <- c(ch4 = 27, n2o = 273, co2 = 1)
result[, co2e := ch4_energy_area_total * gwp["ch4"] +
         n2o_energy_area_total * gwp["n2o"] +
         co2_energy_area_total * gwp["co2"]]

# Calculate intensities
setDT(result)
result[, total_production := sum(production, na.rm = TRUE),
       by = .(area_code, year)]

result[, `:=`(
  land_use_intensity = forestry_area / total_production,   # ha / m³
  gwp_intensity      = co2e          / total_production    # t CO2e / m³
)]

# Clean Inf/NA values with a worldwide fallbacks (production-weighted)
result[!is.finite(land_use_intensity), land_use_intensity := NA_real_]
result[!is.finite(gwp_intensity),      gwp_intensity      := NA_real_]

world_aveage_int <- unique(result[, .(area_code, year, forestry_area, co2e, total_production)],
                           by = c("area_code", "year"))
world_land_int <- world_aveage_int[total_production > 0, sum(forestry_area, na.rm = TRUE) / sum(total_production)]
world_gwp_int  <- world_aveage_int[total_production > 0, sum(co2e, na.rm = TRUE)          / sum(total_production)]

# Impute
result[is.na(land_use_intensity) | land_use_intensity < 1e-06,   land_use_intensity := world_land_int]
result[is.na(gwp_intensity)                                  ,   gwp_intensity      := world_gwp_int]

#in IBIF units
#result[, land_km2 := production * land_use_intensity / 100] # calculate area per item and convert to km2
result[, gwp_kg_co2e  := production * gwp_intensity * 1000] # calculate gwp per item and convert to kg CO2e

saveRDS(result, "data/extensions_raw.rds")



# Correct land_use_intensity outliers using MAI growth-rate bounds  ----------------------------------------------------------
# Source: Table 13 in FAO. 2006. Global planted forests thematic study: results and analysis; https://openknowledge.fao.org/server/api/core/bitstreams/5697e770-6a6b-42b0-90f8-35e1f0e33223/content,
# which can be inserted as original XLSX (if available; auto-download is not possible for this), for convenience is reproduced as .csv in /inst/
if (file.exists("input/forestry_growth_parameters.xlsx")) {
  mai_table <- as.data.table(readxl::read_excel("input/forestry_growth_parameters.xlsx", sheet = "Table13", skip = 2, col_names = FALSE))
  
  setnames(mai_table, c(
    "Species", "Subregion", "Cat", "MAI_min", "MAI_max",
    "Rotation_min", "Rotation_max", "Harvest_min", "Harvest_max"
  ))
} else {
  mai_table <- as.data.table(readr::read_csv("inst/FAO_mai_table.csv"))
}
mai_table <- mai_table[!is.na(Subregion)]

# make ranges (e.g. "19.0-20.0") to their midpoint
midpoint <- function(x) {
  out <- rep(NA_real_, length(x))
  has_range <- grepl("-", x) & !is.na(x)
  out[!has_range] <- suppressWarnings(as.numeric(x[!has_range]))
  if (any(has_range)) {
    parts <- tstrsplit(x[has_range], "-", fixed = TRUE)
    out[has_range] <- (as.numeric(parts[[1]]) + as.numeric(parts[[2]])) / 2
  }
  out
}

mai_table[, `:=`(MAI_min_num = midpoint(MAI_min), MAI_max_num = midpoint(MAI_max))]

# map Table 13's subregions to FORBIO's continent codes
subregion_to_continent <- c(
  "E. & S. Africa"  = "AFR",
  "N Africa"        = "AFR",
  "S. & S.E. Asia"  = "ASI",
  "E. Asia"         = "ASI",
  "W. & C. Asia"    = "ASI",
  "Oceania"         = "OCE",
  "S. America"      = "LAM",
  "Europe"          = "EUR",
  "N. & C. America" = "NAM"
)
mai_table[, continent := subregion_to_continent[Subregion]]

# pool every species/subregion within a continent into one growth-rate bound
continent_mai <- mai_table[, .(
  mai_min = min(MAI_min_num, na.rm = TRUE),
  mai_max = max(MAI_max_num, na.rm = TRUE)
), by = continent]

# regions with no continent match (e.g. "ROW")
global_mai_max <- max(continent_mai$mai_max, na.rm = TRUE)

# NAM's max should match ROW's max
continent_mai[continent == "NAM", mai_max := global_mai_max]

# apply to result table ------------------------------------
result <- merge(result, continent_mai, by = "continent", all.x = TRUE)
result[is.na(mai_max), mai_max := global_mai_max]

# land_use_intensity is in ha/m3 but MAI is in m3/ha/yr
# invert the units -> leads to this kind of "implied yield" of harvest
result[, implied_yield := 1 / land_use_intensity]
result[, implied_yield := fifelse(is.finite(implied_yield), implied_yield, mai_max)]
result[, implied_yield_capped := pmin(pmax(implied_yield, 1), mai_max)]
result[, land_use_intensity_capped := 1 / implied_yield_capped]

# new columns
result[, difference := land_use_intensity_capped - land_use_intensity]
result[, land_km2_capped := production * land_use_intensity_capped / 100]

hist(result$difference)



################################################################################
#---------------------- CHARACTERIZATION FACTORS ------------------------------#
################################################################################

# IBIF: Read and tidy IBIF characterization factors and habitat loss (hl) -----------------------------------
ibif_cf <- as.data.table(readxl::read_excel("input/biodiversity/IBIF_v2.xlsx", sheet = "BIFs per pressure"))
ibif_cf <- ibif_cf[, .(iso3c = ISO3, CO2_plants, CO2_vert, CO2_overall,
                       LU_Pl_plants, LU_Pl_vert, LU_Pl_overall)]

# Load habitat loss to join onto IBIF table
ibif_habitat_loss <- as.data.table(readxl::read_excel("input/biodiversity/IBIF_v2.xlsx", sheet = "BIFs per direct driver"))
ibif_habitat_loss <- ibif_habitat_loss[, .(iso3c = ISO3, HL_Pl_plants, HL_Pl_vert, HL_Pl_overall)]

ibif_cf <- merge(ibif_cf, ibif_habitat_loss, by = "iso3c", all.x = TRUE)

cols <- setdiff(names(ibif_cf), "iso3c")

# keep only countries tracked by FORBIO
ibif_cf <- ibif_cf[iso3c %in% regions$iso3c]

# build ROW as a world average across the tracked countries themselves, matching "result's ROW"
row_avg <- ibif_cf[, lapply(.SD, mean, na.rm = TRUE), .SDcols = cols]
row_avg[, iso3c := "ROW"]
setcolorder(row_avg, c("iso3c", cols))

ibif_cf <- rbind(ibif_cf, row_avg)

# use "China, mainland" factors for Hong Kong and Macao
ibif_cf <- rbind(ibif_cf,
                 ibif_cf[iso3c == "CHN"][, iso3c := "HKG"],
                 ibif_cf[iso3c == "CHN"][, iso3c := "MAC"])


# fill NA with avg of columns
cols <- c("CO2_plants", "CO2_vert", "CO2_overall",
          "LU_Pl_plants", "LU_Pl_vert", "LU_Pl_overall",
          "HL_Pl_plants", "HL_Pl_vert", "HL_Pl_overall")

for (col in cols) {
  col_mean <- mean(ibif_cf[[col]], na.rm = TRUE)
  ibif_cf[is.na(get(col)) | is.nan(get(col)), (col) := col_mean]}


# missing countries from IBIF
setdiff(regions$iso3c, ibif_cf$iso3c)

# BLX: average of Belgium and Luxembourg
blx <- ibif_cf[iso3c %in% c("BEL", "LUX"), lapply(.SD, mean, na.rm = TRUE), .SDcols = cols]
blx[, iso3c := "BLX"]

# SCG: average of Serbia and Montenegro
scg <- ibif_cf[iso3c %in% c("SRB", "MNE"), lapply(.SD, mean, na.rm = TRUE), .SDcols = cols]
scg[, iso3c := "SCG"]

# GRL: average of neighboring countries (Nordic/Arctic) - Denmark technically "owns" Greenland politically,
grl <- ibif_cf[iso3c %in% c("ISL", "NOR", "DNK", "SWE", "FIN"), lapply(.SD, mean, na.rm = TRUE), .SDcols = cols]
grl[, iso3c := "GRL"]

# TKL: average of neighboring Pacific Island countries
tkl <- ibif_cf[iso3c %in% c("WSM", "TON", "FJI", "TUV", "NIU"), lapply(.SD, mean, na.rm = TRUE), .SDcols = cols]
tkl[, iso3c := "TKL"]

# CUW: average of neighboring Caribbean countries
cuw <- ibif_cf[iso3c %in% c("ABW", "TTO", "DOM", "JAM", "BHS"), lapply(.SD, mean, na.rm = TRUE), .SDcols = cols]
cuw[, iso3c := "CUW"]

# bind them all in, replacing the ROW-filled placeholder rows for these 5 codes
ibif_cf <- ibif_cf[!iso3c %in% c("BLX", "SCG", "GRL", "TKL", "CUW")]
ibif_cf <- rbind(ibif_cf, blx, scg, grl, tkl, cuw)

setcolorder(ibif_cf, c("iso3c", cols))

# TODO: which is valid?
# Habitat loss as a difference between last year and this
result[, habitat_loss := pmax(0, land_km2_capped - shift(land_km2_capped, 1L)),
       by = .(iso3c, com_code)] 
# OR
# applying to land area directly, which suggests it is a sub-account of the LU cf?
result[, habitat_loss := land_km2_capped]

# combine impacts and pressures 
ibif <- merge(result, ibif_cf, by = "iso3c", all.x = TRUE, sort = FALSE)

#define the mapping: ibif column -> pressure column, separately for taxa/overall
multiplications <- list(
  c(new_col = "ibif_LU_plants",   ibif = "LU_Pl_plants",  pressure = "land_km2_capped"),
  c(new_col = "ibif_LU_vert",     ibif = "LU_Pl_vert",    pressure = "land_km2_capped"),
  c(new_col = "ibif_LU_overall",  ibif = "LU_Pl_overall", pressure = "land_km2_capped"),
  c(new_col = "ibif_HL_plants",   ibif = "HL_Pl_plants",  pressure = "habitat_loss"),
  c(new_col = "ibif_HL_vert",     ibif = "HL_Pl_vert",    pressure = "habitat_loss"),
  c(new_col = "ibif_HL_overall",  ibif = "HL_Pl_overall", pressure = "habitat_loss"),
  c(new_col = "ibif_CO2_plants",  ibif = "CO2_plants",    pressure = "gwp_kg_co2e"),
  c(new_col = "ibif_CO2_vert",    ibif = "CO2_vert",      pressure = "gwp_kg_co2e"),
  c(new_col = "ibif_CO2_overall", ibif = "CO2_overall",   pressure = "gwp_kg_co2e")
)

ibif_cols <- character(0)
for (m in multiplications) {
  ibif_cols <- c(ibif_cols, m["new_col"])
  ibif[, (m["new_col"]) := get(m["ibif"]) * get(m["pressure"])]
}

# sum up impacts, by species group and combined ------------------------------------
ibif[, ibif_plants_total  := na_sum(ibif_LU_plants,  ibif_CO2_plants)]
ibif[, ibif_vert_total    := na_sum(ibif_LU_vert,    ibif_CO2_vert)]
ibif[, ibif_overall_total := na_sum(ibif_LU_overall, ibif_CO2_overall)]
ibif_cols <- c(ibif_cols, "ibif_plants_total", "ibif_vert_total", "ibif_overall_total")

# tidy ------------------------------------------------------------------------------
ibif <- ibif[, c("year", "iso3c", "area_code", "com_code", ibif_cols), with = FALSE]
#ibif[, unit := "MSA-loss * km2 * yr"]



# LC-Impact: Read and tidy LC-Impact CFs ---------------------------------------------------
lc_impact <- readRDS("data/tidy/lc_impact_country_level_tidy.rds")
lc_impact_cf <- rbindlist(lc_impact, idcol = "category", use.names = TRUE, fill = TRUE)

# keep only the land_forest CF
lc_impact_cf <- lc_impact_cf[type == "land_forest",
                             .(iso3c, cf_land_forest = cf)]

## Special-case iso3c handling for LC-Impact ----------
# Codes in FORBIO's regions but absent from LC-Impact's country list. Each is filled
# with the mean CF of geographical neighbors or ecological equivalents. ROW-filled
# placeholder rows for these codes are replaced below.

setdiff(regions$iso3c, lc_impact_cf$iso3c) # in FORBIO but not LC-impact
setdiff(lc_impact_cf$iso3c, regions$iso3c) # in LC-impact, but not FORBIO

cols <- setdiff(names(lc_impact_cf), "iso3c")   # or your pre-defined `cols` vector

# BLX: average of Belgium and Luxembourg
blx <- lc_impact_cf[iso3c %in% c("BEL", "LUX"),
                    lapply(.SD, mean, na.rm = TRUE), .SDcols = cols]
blx[, iso3c := "BLX"]

# CXR: Christmas Island (AU external territory, Indian Ocean) - AU + Indonesia neighbors
cxr <- lc_impact_cf[iso3c %in% c("AUS", "IDN"),
                    lapply(.SD, mean, na.rm = TRUE), .SDcols = cols]
cxr[, iso3c := "CXR"]

# CCK: Cocos (Keeling) Islands (AU external territory, Indian Ocean) - same region as CXR
cck <- lc_impact_cf[iso3c %in% c("AUS", "IDN"),
                    lapply(.SD, mean, na.rm = TRUE), .SDcols = cols]
cck[, iso3c := "CCK"]

# NRU: Nauru (Micronesian atoll) - Micronesian/Melanesian neighbors
nru <- lc_impact_cf[iso3c %in% c("FSM", "KIR", "MHL", "SLB"),
                    lapply(.SD, mean, na.rm = TRUE), .SDcols = cols]
nru[, iso3c := "NRU"]

# SCG: Serbia and Montenegro
scg <- lc_impact_cf[iso3c %in% c("SRB", "MNE"),
                    lapply(.SD, mean, na.rm = TRUE), .SDcols = cols]
scg[, iso3c := "SCG"]

# SPM: Saint Pierre and Miquelon (FR territory off Newfoundland) - Canadian proximity
spm <- lc_impact_cf[iso3c %in% c("CAN"),
                    lapply(.SD, mean, na.rm = TRUE), .SDcols = cols]
spm[, iso3c := "SPM"]

# TKL: Tokelau (NZ territory, Pacific) - Polynesian neighbors
tkl <- lc_impact_cf[iso3c %in% c("WSM", "TON", "FJI", "TUV", "NIU"),
                    lapply(.SD, mean, na.rm = TRUE), .SDcols = cols]
tkl[, iso3c := "TKL"]

# PSE: Palestine - Geographic neighbors
pse <- lc_impact_cf[iso3c %in% c("ISR", "JOR", "EGY"),
                    lapply(.SD, mean, na.rm = TRUE), .SDcols = cols]
pse[, iso3c := "PSE"]

# Bind all specials in, replacing any ROW-filled placeholder rows for these codes
special_codes <- c("BLX", "CXR", "CCK", "NRU", "SCG", "SPM", "TKL", "PSE")
lc_impact_cf <- lc_impact_cf[!iso3c %in% special_codes]
lc_impact_cf <- rbind(lc_impact_cf, blx, cxr, cck, nru, scg, spm, tkl, pse)

setcolorder(lc_impact_cf, c("iso3c", cols))



# LC-Impact v1.3: Read and tidy -----------------------------------------------------
lc_impact_v13 <- readRDS("data/tidy/lc_impact_v13_country_level_tidy.rds")
lc_impact_v13_cf <- rbindlist(lc_impact_v13, idcol = "category", use.names = TRUE, fill = TRUE)

# Keep only the land_forest CF (same pressure name as v2, enforced via conc).
# Rename to cf_land_forest_v13 so v2 and v1.3 can coexist in the result table.
lc_impact_v13_cf <- lc_impact_v13_cf[type == "land_forest",
                                     .(iso3c, cf_land_forest_v13 = cf)]

## Special-case iso3c handling for LC-Impact v1.3 ----------
# v1.3 has 10 FORBIO regions missing (vs 8 in v2): BLX, HKG, MAC, FSM, NRU, ANT,
# NIU, SCG, SPM, TKL. Codes shared with v2 reuse the same proxies for methodological
# consistency; v1.3-only codes (HKG, MAC, FSM, ANT, NIU) use biogeographical neighbors.
# ROW-filled placeholder rows for these codes are replaced below.

cat("In FORBIO but not v1.3 LC-Impact:
"); print(setdiff(regions$iso3c, lc_impact_v13_cf$iso3c))
cat("In v1.3 LC-Impact but not FORBIO:
"); print(setdiff(lc_impact_v13_cf$iso3c, regions$iso3c))

cols <- setdiff(names(lc_impact_v13_cf), "iso3c")

# --- Codes shared with v2 ---

# BLX: average of Belgium and Luxembourg
blx <- lc_impact_v13_cf[iso3c %in% c("BEL", "LUX"),
                        lapply(.SD, mean, na.rm = TRUE), .SDcols = cols]
blx[, iso3c := "BLX"]

# SCG: Serbia and Montenegro
scg <- lc_impact_v13_cf[iso3c %in% c("SRB", "MNE"),
                        lapply(.SD, mean, na.rm = TRUE), .SDcols = cols]
scg[, iso3c := "SCG"]

# SPM: Saint Pierre and Miquelon (FR territory off Newfoundland) - Canadian proximity
spm <- lc_impact_v13_cf[iso3c %in% c("CAN"),
                        lapply(.SD, mean, na.rm = TRUE), .SDcols = cols]
spm[, iso3c := "SPM"]

# TKL: Tokelau (NZ territory, Pacific) - NIU dropped (also missing in v1.3)
tkl <- lc_impact_v13_cf[iso3c %in% c("WSM", "TON", "FJI", "TUV"),
                        lapply(.SD, mean, na.rm = TRUE), .SDcols = cols]
tkl[, iso3c := "TKL"]

# NRU: Nauru (Micronesian atoll) — FSM dropped (also missing in v1.3)
nru <- lc_impact_v13_cf[iso3c %in% c("KIR", "MHL", "SLB"),
                        lapply(.SD, mean, na.rm = TRUE), .SDcols = cols]
nru[, iso3c := "NRU"]

# --- v1.3-only codes ---

# HKG: Hong Kong SAR - mainland China as biogeographical/climatic proxy
hkg <- lc_impact_v13_cf[iso3c == "CHN",
                        lapply(.SD, mean, na.rm = TRUE), .SDcols = cols]
hkg[, iso3c := "HKG"]

# MAC: Macau SAR - mainland China as biogeographical/climatic proxy
mac <- lc_impact_v13_cf[iso3c == "CHN",
                        lapply(.SD, mean, na.rm = TRUE), .SDcols = cols]
mac[, iso3c := "MAC"]

# FSM: Federated States of Micronesia - Micronesian neighbors
fsm <- lc_impact_v13_cf[iso3c %in% c("KIR", "MHL", "PLW"),
                        lapply(.SD, mean, na.rm = TRUE), .SDcols = cols]
fsm[, iso3c := "FSM"]

# ANT: Netherlands Antilles (historical) - Caribbean neighbors
ant <- lc_impact_v13_cf[iso3c %in% c("ABW", "TTO", "DOM", "JAM", "BHS"),
                        lapply(.SD, mean, na.rm = TRUE), .SDcols = cols]
ant[, iso3c := "ANT"]

# NIU: Niue (NZ-associated Polynesian island) - Polynesian neighbors (ex NIU)
niu <- lc_impact_v13_cf[iso3c %in% c("WSM", "TON", "FJI", "TUV"),
                        lapply(.SD, mean, na.rm = TRUE), .SDcols = cols]
niu[, iso3c := "NIU"]

# Bind all specials in, replacing any ROW-filled placeholder rows for these codes
special_codes_v13 <- c("BLX", "SCG", "SPM", "TKL", "NRU",
                       "HKG", "MAC", "FSM", "ANT", "NIU")
lc_impact_v13_cf <- lc_impact_v13_cf[!iso3c %in% special_codes_v13]
lc_impact_v13_cf <- rbind(lc_impact_v13_cf,
                          blx, scg, spm, tkl, nru,
                          hkg, mac, fsm, ant, niu)

setcolorder(lc_impact_v13_cf, c("iso3c", cols))

# Verify no unresolved codes remain
stopifnot(length(setdiff(regions$iso3c, lc_impact_v13_cf$iso3c)) == 0)



# Combine impacts and pressures -----------------------------------------------
# Unit conversion: PDF/ha -> PDF/km2  (1 km2 = 100 ha), to match land_km2_capped unit.
# Applied BEFORE merging so the converted value propagates into the pressure table.
lc_impact_cf[,     cf_land_forest     := cf_land_forest     * 100]
lc_impact_v13_cf[, cf_land_forest_v13 := cf_land_forest_v13 * 100]

# Merge both CF tables into the pressure table in sequence
lc_impact <- merge(result,    lc_impact_cf,     by = "iso3c", all.x = TRUE, sort = FALSE)
lc_impact <- merge(lc_impact, lc_impact_v13_cf, by = "iso3c", all.x = TRUE, sort = FALSE)

# Multiply CFs with land pressure to get PDF*yr impacts
lc_impact[, `:=`(LC_impact_land_forest     = cf_land_forest     * land_km2_capped,
                 LC_impact_land_forest_v13 = cf_land_forest_v13 * land_km2_capped)]

# Tidy -----------------------------------------------------------------------
lc_impact_cols <- c("LC_impact_land_forest", "LC_impact_land_forest_v13")
lc_impact <- lc_impact[, c("year", "iso3c", "area_code", "com_code", lc_impact_cols),
                       with = FALSE]
# lc_impact[, unit := "Global PDF * yr"]  # km2 cancels out




# Deduce: Land use change (LUC) --------------------
# v.2.2 https://doi.org/10.5281/zenodo.25410316
# get data
if(!file.exists("input/deforest.xlsx")) {
  download.file("https://zenodo.org/records/25410316/files/1.%20DeDuCE_Deforestation%20attributed%20to%20agricultural%20and%20forestry%20commodities%20(2001-2024).xlsx", destfile = "input/deforest.xlsx", method="auto")
}
deduce_deforest <- as.data.table(readxl::read_xlsx("input/deforest.xlsx"))

# filter deduce to plantation forests
deduce_deforest <- deduce_deforest[`Commodity group` == "Forest plantation"]

# add area codes
deduce_deforest <- deduce_deforest[Year %in% years]
deduce_deforest[, `:=` (area_code = regions$area_code[match(ISO, regions$iso3c)])]

# Deal with Sudan
deduce_deforest[ISO == "SDN and SSD", ISO := "SDN"]

# set value columns
cols <-   c("Deforestation attribution, unamortized (ha)",
            "Deforestation risk, amortized (ha)",
            "Deforestation emissions excl. peat drainage, unamortized (MtCO2)",
            "Deforestation emissions excl. peat drainage, amortized (MtCO2)",
            "Peatland drainage emissions (MtCO2)",
            "Deforestation emissions incl. peat drainage, amortized (MtCO2)")

# Aggregate to one set of values by country-year pair
deduce_deforest[!ISO %in% regions$iso3c, `:=` (area_code = 999)]
deduce_deforest <- deduce_deforest[, lapply(.SD, sum, na.rm = TRUE),
                 by = .(area_code, Year),
                 .SDcols = cols]
setnames(deduce_deforest, "Year", "year")

# Keep amortized, total emissions and land attribution (for luc pressures) and convert Mt to t
forest_em <- forest[, .(area_code, item_code, year, value = 
                          `Deforestation emissions excl. peat drainage, amortized (MtCO2)`*
                          1e6)]
luc <- forest[, .(area_code, item_code, year, value = 
                    `Deforestation risk, amortized (ha)`)]

# format luc/forest_em, would need to be saved in the next step
luc[, comm_code := items$comm_code[match(item_code, items$item_code)]]






################################################################################
#---------------------------------IO STRUCTURE  -------------------------------#
################################################################################
io <- read.csv("/mnt/nfs_fineprint/tmp/forbio/io_labels.csv")

E <- list()
for (yr in years) {
  res_yr       <- result[year == yr, .(area_code, com_code, land_km2_capped, gwp_kg_co2e)]
  ibif_yr      <- ibif[year == yr,      c("area_code", "com_code", ..ibif_cols)]
  lc_impact_yr <- lc_impact[year == yr, c("area_code", "com_code", ..lc_impact_cols)]
  
  extension <- res_yr[io, on = .(area_code, com_code)]
  extension <- ibif_yr[extension, on = .(area_code, com_code)]
  extension <- lc_impact_yr[extension, on = .(area_code, com_code)]
  
  # reorder columns: io labels + pressures + ibif + lc_impact
  setcolorder(extension,
              c(names(io), "land_km2_capped", "gwp_kg_co2e",
                ibif_cols, lc_impact_cols))
  
  E[[as.character(yr)]] <- extension
}



# Store results ------------------------------------------------------

saveRDS(E, "/mnt/nfs_fineprint/tmp/forbio/E.rds")

# tidy
rm(list = ls())
gc()