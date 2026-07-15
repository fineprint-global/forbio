library("data.table")
library("tidyverse")
library("Matrix")
library("zoo")
source("R/01_tidy_functions.R")

regions <- fread("inst/regions.csv")
regions <- regions[forbio==TRUE]
items <- fread("inst/items.csv")[1:23]

# Land use ---------------------------------------------------------------------
forestArea <- read_csv("input/FRA_Years_variables/1a_forestArea_2026-07-15.csv")
plantedForest <- read_csv("input/FRA_Years_variables/1b_plantedForest_2026-07-15.csv")
prim_biodiv <- read_csv("input/FRA_Years_variables/3a_prim_biodiv_2026-07-15.csv")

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
  filter(year >= 2010 & year <= 2023)  # TODO: provide Gloria for years back until 1995, to cover all years in the variable years


# estimate forestry area
# forestry_df <- min((forestArea - prim_biodiv), plantedForest)

# Estimate forestry area using element-wise minimum
forestry_df <- forestry_df %>%
  mutate(
    forestry_area = pmin(
      `1a_forestArea` - `3a_prim_biodiv`,
      `1b_plantedForest`,
      na.rm = TRUE
    )
  )

forestry_df <- merge(regions, forestry_df, by.x = "iso3c", by.y = "iso3", all.x = T, sort = F)



# Emissions ---------------------------------------------------------------------

# get total on-farm energy use from FAO
energy_emissions_FAO <- readRDS("input/energy_emissions_tidy.rds") # TODO: provide tidy function for website data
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
gloria_satellite_e <- readRDS("input/gloria_satellite_e.rds")
gloria_satellite_e <- gloria_satellite_e[year %in% years]

# Remove 249/Yemen "DYE" area code, as only the "YEM" area code is used in the FAO data concordance
# gloria_satellite_e <- gloria_satellite_e[gloria_region_code != "DYE"]

# use OECD or EDGAR for calculations
gloria_satellite_e$gloria_e <- gloria_satellite_e$`'co2_excl_short_cycle_org_c_total_EDGAR_consistent'`

# optional: view unmerged regions (should be empty)
setdiff(unique(regions$code), unique(gloria_satellite_e$fabio_area_code))

# sum up ROW regions
# gloria_satellite_e <- rbind(
#   gloria_satellite_e[fabio_area_code != 999],
#   gloria_satellite_e[fabio_area_code == 999,
#                      c(list(gloria_region_code = "ROW",
#                             fabio_area         = "Rest of World",
#                             gloria_region_name = "Rest of World"),
#                        lapply(.SD, sum, na.rm = TRUE)),
#                      by = .(year, gloria_sector_code, gloria_sector_name),
#                      .SDcols = setdiff(names(gloria_satellite_e)[sapply(gloria_satellite_e, is.numeric)],
#                                        c("fabio_area_code", "year", "gloria_sector_code"))
#   ][, fabio_area_code := 999]
# )

# compute shares of each of the 23 Gloria sectors of emissions within a year and Fabio regions (XEU, XUS etc gloria regions will all get the same shares; a technological assumption)
gloria_satellite_e[, total_e_region_year := sum(gloria_e, na.rm = TRUE), 
                   by = .(gloria_region_code, year)]
gloria_satellite_e[, emission_share := gloria_e / total_e_region_year]


# Montenegro and Serbia do not have emissions data in Gloria, so Rest-of-World sector shares can be copied (only shares, not totals, so no double-counting)
# this was done with Gloria XEU shares before, but that results in double-execution of share calculations with current filtering, so it is skipped here
row_shares <- gloria_satellite_e[, 
                                 .(emission_share = sum(gloria_e, na.rm = TRUE)), 
                                 by = .(year, gloria_sector_code)
]

# Normalize to sum to 1 within each year
row_shares[, row_share := emission_share / sum(emission_share, na.rm = TRUE), 
           by = year]

# Verify it sums to 1
row_shares[, sum(emission_share), by = year]

# Assign ROW shares to Montenegro and Serbia
gloria_satellite_e[is.na(emission_share),
                   emission_share := row_shares[.SD,
                                                on = c("year", "gloria_sector_code"),
                                                x.row_share]]

# Sanity check: the shares need to be one for all gloria countries and years
# stopifnot(all(round(gloria_satellite_e[, .(total = sum(emission_share)), by = .(year, fabio_area_code)]$total, 12) == 1)) # small deviations due to floating-point are caught by round

# this step splits out forestry emissions from the agriculture sector
forestry_shares <- gloria_satellite_e[, .(
  crop_share     = sum(emission_share[gloria_sector_code %in% 1:15]),
  animal_share   = sum(emission_share[gloria_sector_code %in% 16:20]),
  forestry_share = sum(emission_share[gloria_sector_code == 21]),
  fishery_share  = sum(emission_share[gloria_sector_code %in% c(22, 23)]),
  other_share = sum(emission_share[gloria_sector_code != 21])
), by = .(gloria_region_code, year)]

# prepare to apply shares of forestry versus other sectors to FAO emissions totals
energy_emissions_FAO <- energy_emissions_FAO[
  forestry_shares,
  on = .(iso3c = gloria_region_code, year),
  nomatch = 0]

# calculate the parts of the total assigned to forestry and agriculture (incl. fishery) respectively
energy_emissions_FAO <- rbindlist(list(
  energy_emissions_FAO[, .(area_code,
                           year,
                           sector = "Forestry", # for Forbio
                           ch4_energy_area_total = ch4_energy_area_total * forestry_share,
                           co2_energy_area_total = co2_energy_area_total * forestry_share,
                           n2o_energy_area_total = n2o_energy_area_total * forestry_share )],
  energy_emissions_FAO[, .(area_code,
                           year,
                           sector = "Agriculture/fish",
                           ch4_energy_area_total = ch4_energy_area_total * other_share,
                           co2_energy_area_total = co2_energy_area_total * other_share,
                           n2o_energy_area_total = n2o_energy_area_total * other_share)]
))

# Sort the result to original column order
setorder(energy_emissions_FAO, area_code, year, sector)

# There are 181 Fabio area codes, but FAO has data for 156 only, so that the FAO ROW account has to be further subdivided off 

# display unmatched areas
setdiff(unique(regions$area_code), unique(energy_emissions_FAO$area_code))
fao_unassigned_areas <- c(setdiff(unique(regions$area_code), unique(energy_emissions_FAO$area_code)), 999L)

# split the FAO totals by estimated GLORIA-based emissions, with the same table as the one used for forestry shares
fao_totals_split_key <- gloria_satellite_e[
  fabio_area_code %in% fao_unassigned_areas,
  .(gloria_e = sum(gloria_e, na.rm = TRUE)),
  by = .(fabio_area_code, year)
]

# calculate shares
fao_totals_split_key[, share := gloria_e / sum(gloria_e, na.rm = TRUE), by = year]

# distribute FAO ROW totals to shares of areas, by-year
fao_totals_redistributed <- fao_totals_split_key[
  energy_emissions_FAO[area_code == 999L],
  on = "year",
  allow.cartesian = TRUE
]

# calculate supplementary table with imputed emissions shares for the rest-of-world countries
fao_totals_redistributed <- fao_totals_redistributed[, .(
  area_code             = fabio_area_code,
  year                  = year,
  sector                = sector,
  ch4_energy_area_total = ch4_energy_area_total * share,
  co2_energy_area_total = co2_energy_area_total * share,
  n2o_energy_area_total = n2o_energy_area_total * share
)]

# re-combine with main FAO data
# resulting table has 181 regions, sums to the same totals as original FAO account sans forestry
energy_emissions_FAO <- rbind(
  energy_emissions_FAO[area_code != 999L],
  fao_totals_redistributed
)

# Keep only forestry part
energy_emissions_FAO <- energy_emissions_FAO[sector == "Forestry"]

forestry_df <- merge(forestry_df, energy_emissions_FAO, by = c("area_code", "year"), all.x = T, sort = F)

forestry_df <- forestry_df %>% select(-c("area", "continent", "forbio", "baci_code", "name", "sector"))



# Biodiversity ---------------------------------------------------------------------

# match with CFs





# Store results ------------------------------------------------------

saveRDS(extensions, "/mnt/nfs_fineprint/tmp/forbio/E.rds")

