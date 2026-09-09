# ==============================================================================
# Author: Paul Höfle, 30.7.2026
#
# Reduced version of FABIO x Gloria concordance script. In the context of FORBIO, Gloria data is used to separate Forestry sector emissions from FAO agriculture accounts in 12_Extensions.R
# ==============================================================================
library(data.table)
library(readxl)
library(qs2)

# Configuration -----------------------------------------------------------
# Paths
GLORIA_README_PATH      <- "/mnt/nfs_fineprint/tmp/gloria/v060-compiled/labels/GLORIA_ReadMe_060.xlsx"
GLORIA_V_DIR            <- "/mnt/nfs_fineprint/tmp/gloria/v060-compiled/IOTs_producer_prices/V"
GLORIA_X_DIR            <- "/mnt/nfs_fineprint/tmp/gloria/v060-compiled/IOTs_producer_prices/X"
GLORIA_E_DIR            <- "/mnt/nfs_fineprint/tmp/gloria/v060-compiled/satellites" 

# Concordance files
AREA_CONC_PATH          <- "inst/concordance_areas_gloria_fabio.csv"

# User-selected sectors and satellite indicators, as documented in the Gloria Readme XLSX
GLORIA_E_FILTERS         <- c("'co2_excl_short_cycle_org_c_total_EDGAR_consistent'", # note the backticks in the variable naming, this is not cleaned for the sake of naming uniformity
                              "'co2_excl_short_cycle_org_c_total_OECD_consistent'")
GLORIA_SECTOR_FILTER    <- c(1:23)
years                   <- 1990:2025

# GLORIA dimensions + indexing --------------------------------------------
message("Loading GLORIA dimension labels ...")

regions_tbl <- as.data.table(read_excel(GLORIA_README_PATH, sheet = "Regions"))
sectors_tbl <- as.data.table(read_excel(GLORIA_README_PATH, sheet = "Sectors"))
setorder(sectors_tbl, Lfd_Nr)

n_va      <- nrow(read_excel(GLORIA_README_PATH, sheet = "Value added and final demand"))
n_regions <- nrow(regions_tbl)
n_sectors <- nrow(sectors_tbl)
n_cols    <- n_regions * n_sectors

message(sprintf(
  "  %d regions × %d sectors = %d columns;  %d VA accounts per region.",
  n_regions, n_sectors, n_cols, n_va
))

col_idx <- data.table(
  col                = seq_len(n_cols),
  gloria_region_code = rep(regions_tbl$Region_acronyms,    each  = n_sectors),
  gloria_region_name = rep(regions_tbl$Region_names,       each  = n_sectors),
  gloria_sector_code = rep(as.integer(sectors_tbl$Lfd_Nr), times = n_regions),
  gloria_sector_name = rep(sectors_tbl$Sector_names,       times = n_regions)
)


# Concordance table ------------------------------------------------------
message("Loading concordance CSV ...")

area_conc <- fread(AREA_CONC_PATH)[
  !is.na(GLORIA_region_code) & GLORIA_region_code != "" &
    !is.na(FABIO_area_code),
  .(gloria_region_code = as.character(GLORIA_region_code),
    fabio_area_code    = as.integer(FABIO_area_code),
    fabio_area         = FABIO_area)
]
area_conc <- unique(
  area_conc[
    !is.na(gloria_region_code) & gloria_region_code != "" &
      !is.na(fabio_area_code)
  ]
)

# Import Gloria vectors ---------------------------------------------------
# this part imports the selected values (configuration section)
# it only works with GLORIA-data at this stage

# process the user-selected GLORIA satellite indicators into a simple helper table for use in the loop
satellite_labels <- as.data.table(read_excel(GLORIA_README_PATH, sheet = "Satellites"))
satellite_index <- satellite_labels[Sat_indicator %in% GLORIA_E_FILTERS]
stopifnot(nrow(satellite_index) == length(GLORIA_E_FILTERS)) # Error check: indicates the indicator name is not availible

process_year_gloria <- function(yr) {
  x_path <- sprintf("%s/X_%d.qs2", GLORIA_X_DIR, yr)
  e_path <- sprintf("%s/TQ_%d.qs2", GLORIA_E_DIR, yr)
  
  # !file.exists(v_path) || 
  if (!file.exists(x_path)|| !file.exists(e_path)) {
    message("  Year ", yr, ":X or E missing, skipping.")
    return(NULL)
  }
  
  message("  Year ", yr, " ...")
  X_vec <- as.numeric(qs_read(x_path))
  E_mat <- as.matrix(qs_read(e_path))
  
  stopifnot(
    length(X_vec) == n_cols,
    ncol(E_mat) == n_cols
  )
  
  # slightly negative values are problematic for inversion - they are treated as data errors and set to 0
  X_vec[X_vec < 0] <- 0
  E_mat[E_mat < 0] <- 0
  
  E_mat <- E_mat * 1000 # convert from kt to t
  X_vec <- X_vec * 1000 # convert from k USD to USD (for comparison to FABIO dollar accounts)
  
  # Processing: Start with the base columns
  dt <- data.table(col = seq_len(n_cols), gloria_x = X_vec)
  
  # Assign labels
  dt <- col_idx[dt, on = "col"]
  dt[, col := NULL]
  dt[, year := yr]
  
  # Add each stressor as a separate column
  for (i in seq_len(nrow(satellite_index))) {
    stressor_name <- satellite_index$Sat_indicator[i]
    row_index <- satellite_index$Lfd_Nr[i]  # Get the actual row number in E_mat
    dt[, (stressor_name) := E_mat[row_index, ]]
  }
  
  dt[] # return processed table of selected value vectors + labels
}

x_files    <- list.files(GLORIA_X_DIR, pattern = "^X_\\d+\\.qs2$")
disk_years <- sort(as.integer(gsub("X_|\\.qs2", "", x_files)))
stopifnot(length(disk_years) > 0)

import_years   <- intersect(disk_years, years)
missing <- setdiff(years, disk_years)

stopifnot(length(import_years) > 0)
message(sprintf(
  "GLORIA X directory holds %d import_years (%d-%d); loading %d of them (%d-%d) for this run.",
  length(disk_years), min(disk_years), max(disk_years),
  length(import_years),      min(import_years),      max(import_years)
))

message("Loading GLORIA tables")
gloria_satellite_e <- rbindlist(lapply(import_years, process_year_gloria))

# Filter to relevant GLORIA sectors and value columns ---------------------
gloria_satellite_e <- gloria_satellite_e[gloria_sector_code %in% GLORIA_SECTOR_FILTER]
setcolorder(gloria_satellite_e, c("gloria_region_code", "gloria_region_name", "year",
                                  "gloria_sector_code", "gloria_sector_name", 
                                  "gloria_x", GLORIA_E_FILTERS))

# apply FABIO area concordance --------------------------------------------
# TODO: identical to data version here; the area join is not needed as it works off ISO3c
# dims are 191 * 23 * 14 after the join, so there are some areas (999 ROW and 249 Yemen) that need to be summed in the subsequent script.
# gloria_satellite_e <- area_conc[
#   gloria_satellite_e,
#   on = "gloria_region_code",
#   allow.cartesian = TRUE,
#   nomatch = NULL
# ]

# save result -------------------------------------------------------------
saveRDS(gloria_satellite_e, "data/tidy/gloria_satellite_e.rds")