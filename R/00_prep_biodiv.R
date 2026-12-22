# ==============================================================================
# Author: Paul Höfle, 21.12.2026
# 
# First part: Script to auto-download Intactness-Based Impact Factors (IBIF) from Zenodo
# Second part: Adapted from FABIO 12_07 to auto-download LC-impact CFs
# Third part: Adapted from FABIO 12_07 to do the save for LC-impact v1.3
# ==============================================================================

# Download Intactness-Based Impact Factors (IBIF) -------------

# This automatically downloads the IBIF (Intactness-based biodiversity impact factors) to the right location
# Source: Marques, A., van der Marel, M., & Schipper, A. M. (2025). IBIF: Intactness-based biodiversity impact factors [Dataset]. In Scientific Data (Vol. 12, p. 1660). Zenodo. https://doi.org/10.5281/zenodo.16234138

# Insert link to current IBIF version
doi <- "10.5281/zenodo.16234138"
dest_dir <- path.expand("~/forbio/input/biodiversity")

# only run API calls if file is not present yet
if (!file.exists("input/biodiversity/IBIF_v2.xlsx")) {
  # Retrieve record metadata
  api_url <- paste0(
    "https://zenodo.org/api/records/",
    sub(".*zenodo\\.", "", doi)
  )
  metadata <- jsonlite::fromJSON(api_url)
  
  # Assign the matching file to be downloaded
  xlsx_file <- metadata$files[grepl("\\.xlsx$", metadata$files$key, ignore.case = TRUE),]
  
  # Download the file
  download.file(
    xlsx_file$links$self[1],
    destfile = file.path(dest_dir, xlsx_file$key[1]),
    mode = "wb"
  )
}

rm(list=ls())

# Download and prep LC-Impact -------------

library(data.table)
library(tidyverse)
library(readxl)
source("R/01_tidy_functions.R")
source("R/00_prep_functions.R")

conc <- fread("inst/conc_biodiversity_cfs.csv")
regions <- fread("inst/regions.csv")
regions <- regions[forbio==TRUE]

path_lc <- "input/biodiversity/LC_impact/"

# Note: Before downloading a new version, you must delete all files in path_lc!

# Get data (LC-Impact) -----------------
## LC-Impact ----------------
files <- c(land_use                      = "6_CF_LAND_USE.zip")

# Download LC-Impact from Zenodo (latest version 2 as of November 23, 2026)
fa_dl(file = files, path = path_lc, link = "https://zenodo.org/records/24467439/files/")

# Define file patterns
patterns <- c("EQ_LandUse_gloPDF_Country_Aggregated")

# Identify matching files within ZIP archives
extr <- mapply(function(file, pattern) {
  contents <- unzip(file.path(path_lc, file), list = TRUE)$Name
  
  matches <- contents[grepl(
    paste0("^", basename(pattern), "_[0-9]{4}-[0-9]{2}-[0-9]{2}\\.xlsx$"),
    basename(contents),
    ignore.case = TRUE
  )]
  
  if (length(matches) != 1L)
    stop("Expected exactly one matching file for: ", pattern,
         "\nMatches found: ", length(matches),
         "\nAvailable files:\n", paste(contents, collapse = "\n"))
  
  matches
}, files, patterns, USE.NAMES = FALSE)

# Extract from ZIP files
fa_extract(path_in = path_lc,
           files = files,
           path_out = path_lc,
           name = names(files),
           extr = extr,
           col_types = rep(list(NULL), length(files)),
           read_method = rep("read_xlsx", length(files)))

# Tidy directory
dirs <- list.dirs(path_lc, recursive = FALSE)
dirs <- dirs[basename(dirs) %in% c("CF_LAND_USE")]
unlink(dirs, recursive = TRUE)

# Combine all LC-Impact data in one list
# The code below is equivalent for a single file, the fully listed version is kept for future extensibility 
# files <- list.files(path = "input/biodiversity/LC_impact", 
#                     pattern = ".rds$", 
#                     full.names = TRUE)
# 
# LC_list <- lapply(files, readRDS)
# 
# LC_patterns <- c(land_use                   = "EQ_LandUse_gloPDF_Country_Aggregated")
# 
# LC_names <- vapply(LC_patterns, function(pattern) {
#   matches <- list.files(
#     path_lc,
#     pattern = paste0("^", pattern, "_[0-9]{4}-[0-9]{2}-[0-9]{2}\\.rds$"),
#     ignore.case = TRUE
#   )
# 
#   if (length(matches) != 1L)
#     stop("Expected exactly one matching file for: ", pattern)
# 
#   matches
# }, character(1))
# 
# names(LC_list) <- names(LC_names)[match(basename(files), LC_names)]
lu_file <- list.files(path_lc,
                      pattern = "^EQ_LandUse_gloPDF_Country_Aggregated_[0-9]{4}-[0-9]{2}-[0-9]{2}\\.rds$",
                      full.names = TRUE)
stopifnot(length(lu_file) == 1L)

LC_list <- list(land_use = readRDS(lu_file))

# Rename, tidy regions --------------------
# tidy data.tables within the lists
cols_remove <- c("FLOW_casnumber", "LCIAMethod_spatialResolution", "CF_Uncertainty_Lower",
                 "CF_Uncertainty_Higher",  "Species", "Matching_Flow_Status",
                 "Matching_Compartment_Status", "Matching_Compartment",
                 "LCIAMethod_type", "LCIAMethod_name", "CF_derivation",
                 "Matching_CF")
old_names <- c("FLOW_uuid", "FLOW_name", "LCIAMethod_location",
               "LCIAMethod_location_name", "CF", "CF_unit", 
               "CF_indicatorScale",  "FLOW_class0", "FLOW_class1",
               "FLOW_class2", "LCIAMethod_realm", "LCIAMethod_mathematicalApproach",
               "Scenario", "FD_metric")
new_names <- c("flow_id", "flow", "iso3c",
               "area", "cf", "cf_unit", 
               "cf_indicator_scale",  "flow_class0", "flow_class1",
               "flow_class2", "realm", "approach",
               "scenario", "fd_metric")

LC_list <- lapply(LC_list, function(dt) tidy_cfs(dt))

# For LC: use global values for RoW, where relevant, exclude countries not in FABIO
LC_list <- lapply(LC_list, function(dt) { # was LC_list[c(4:7)]
  dt_row <- unique(dt[iso3c == "GLO"])
  dt_row <- dt_row[, `:=` (iso3c = "ROW", area = "RoW")]
  dt <- dt[iso3c %in% regions$iso3c]
  dt <- rbind(dt, dt_row)
})

# Value choices, unit conversions (LC) --------
key_cols <- c("flow_id", "flow", "iso3c", "area", "cf", "cf_unit", "approach", "realm")

## Land use (LC) ------------------
lu <- LC_list[["land_use"]]
lu <- lu[flow %in% c("forest, intensive") & approach == "Average" &
           (is.na(scenario) |scenario == "original_weighting_land_use" | scenario == "ReCiPe2016 logic")] # scenario only relevant for Row, chose lowest (conservative approach)
lu[, `:=` (cf = cf * 10000, cf_unit = "global PDF*y/ha")] # While the table gives this as PDF/ha, the time-dimension is explicitly stated here for consistency. The values refer to the same concept.
lu <- lu[, ..key_cols]
LC_list[["land_use"]] <- lu

# save ----------
# add pressure types to all CF data.tables
invisible(lapply(names(LC_list), function(nm){
  LC_list[[nm]][, type := conc$fabio_pressure[match(flow_id, conc$flow_id)]]
  LC_list[[nm]][is.na(type), type := conc$fabio_pressure[match(flow, conc$flow)]]
}))

#save
saveRDS(LC_list, "data/tidy/lc_impact_country_level_tidy.rds")




# LC-IMPACT v1.3 (adapted from FABIO, so script numbers referenced are from FABIO repo) ---------
# this section keeps a lot of detail from the full FABIO implementation: 
# effectively, relevant filters are changed; functions for file handling are unchanged

# Reads the LC-IMPACT v1.3 characterization factors (Verones et al. 2020,
# https://doi.org/10.5281/zenodo.6200606) into the same two objects as the v2 set
# above. Both versions are run side by side in 12_8 (LC = v2, LC1 = v1.3), they do
# not replace each other. Everything below carries an "lc13_" prefix, items, conc
# and regions are re-used from the top of this script.
# Value choice: all effects, 100 years -> the time horizon matches the AR6 GWP100
# factors used in 12_5. The certain/all axis has no counterpart elsewhere in FABIO
# and v2 offers no such choice at all, so neither is exposed as an option.

## Settings ------------
path_lc13 <- "~/forbio/input/biodiversity/LC_impact_v13/"
lc13_zip  <- "LC-Impact-v-1-3.zip"

# only these six workbooks are needed, the rasters, shapefiles, GoogleEarth layers
# and the two 100 MB+ USEtox workbooks are irrelevant here
lc13_needed <- c(land_use      = "LC-Impact/11-Land stress/CFs_land_Use_average.xlsx")

# `type` has to be the FABIO pressure name that 12_8 builds its column names from.
# Resolving it through `conc` instead of writing the literal keeps this branch tied
# to the same concordance as the v2 CFs above: rename a pressure in
# inst/conc_biodiversity_cfs.csv and this stops here, rather than silently emitting
# columns that `merging_pressures_impacts()` no longer matches (which would drop the
# CF and leave the extension at zero without an error). Looked up by the v2 BAMBOO
# flow name, so each v1.3 CF is pinned to the v2 CF it is meant to mirror.
lc13_pressure <- function(flow_name) {
  hit <- unique(conc[source == "LC" & flow == flow_name, fabio_pressure])
  if(length(hit) != 1L) {
    stop("Expected exactly one LC pressure in inst/conc_biodiversity_cfs.csv for ",
         "flow '", flow_name, "', found ", length(hit),
         if(length(hit)) paste0(": ", paste(hit, collapse = ", ")) else "", ".")
  }
  hit
}

# v1.3 identifies countries by plain English name, countrycode() resolves most of
# them. These are the ones it misses that are FABIO regions.
lc13_iso_override <- data.table(
  name = c("Byelarus", "Zaire", "Congo DRC", "Western Samoa", "Bahamas, The",
           "Gambia, The", "Myanmar (Burma)", "Tanzania, United Republic of",
           "The Former Yugoslav Republic of Macedonia"),
  iso3c = c("BLR", "COD", "COD", "WSM", "BHS",
            "GMB", "MMR", "TZA",
            "MKD"))

## Download, extract ------------
dir.create(path_lc13, recursive = TRUE, showWarnings = FALSE)

# fa_extract() cannot be used here: it unzips unconditionally and, with the default
# rm = TRUE, deletes the extracted files afterwards. The 4.5 GB archive is only
# needed on the first run, so it is fetched and checked only when a workbook is
# missing and can be deleted afterwards.
lc13_targets <- paste0(path_lc13, lc13_needed)
if(all(file.exists(lc13_targets))) {
  cat("Skipping extraction, already found:", length(lc13_targets),
      "LC-IMPACT v1.3 workbooks\n")
} else {
  options(timeout = max(72000, getOption("timeout")))
  fa_dl(file = lc13_zip, path = path_lc13, link = "https://zenodo.org/records/6200606/files/")
  # a truncated download is indistinguishable from a complete one to file.exists()
  lc13_size <- file.size(paste0(path_lc13, lc13_zip)) / 1e9
  if(is.na(lc13_size) || lc13_size < 4.4) {
    stop("LC-IMPACT v1.3 archive is only ", round(lc13_size, 2),
         " GB, expected ~4.5 GB. Delete it and resume the download.")
  }
  lc13_todo <- lc13_needed[!file.exists(lc13_targets)]
  cat("Extracting", length(lc13_todo), "of", length(lc13_needed),
      "LC-IMPACT v1.3 workbooks\n")
  invisible(lapply(lc13_todo, function(f) {
    unzip(paste0(path_lc13, lc13_zip), files = f, exdir = path_lc13)
  }))
  if(!all(file.exists(lc13_targets))) {
    stop("Extraction failed for:\n\t",
         paste(lc13_needed[!file.exists(lc13_targets)], collapse = ",\n\t"))
  }
}

## Helpers ------------
# read a sheet raw: no header assumption, everything character. v1.3 headers sit on
# row 1, 2 or 3 depending on the workbook.
lc13_read_raw <- function(path, sheet) {
  x <- readxl::read_excel(path, sheet = sheet, col_names = FALSE,
                          col_types = "text", .name_repair = "minimal")
  as.data.table(setNames(as.list(x), paste0("v", seq_along(x))))
}

lc13_sheet <- function(path, pattern) {
  sheets <- readxl::excel_sheets(path)
  hit <- grep(pattern, sheets, ignore.case = TRUE)
  if(length(hit) != 1L) {
    stop("Expected exactly one sheet matching '", pattern, "' in ", basename(path),
         ". Sheets are: ", paste(sheets, collapse = " | "), ".")
  }
  sheets[hit]
}

lc13_col <- function(hdr, pattern, what) {
  hit <- grep(pattern, hdr, ignore.case = TRUE)
  if(length(hit) != 1L) {
    stop("Expected exactly one column matching '", pattern, "' for ", what,
         ", found ", length(hit), ": ", paste(hdr[hit], collapse = " | "), ".")
  }
  hit
}

lc13_hdr_row <- function(raw, pattern, what) {
  hit <- grep(pattern, trimws(raw[[1L]]))
  if(!length(hit)) stop("No header row matching '", pattern, "' in ", what, ".")
  hit[1L]
}

lc13_names <- function(raw, hdr_row) {
  nms <- trimws(unlist(raw[hdr_row], use.names = FALSE))
  bad <- is.na(nms) | !nzchar(nms)
  nms[bad] <- paste0("v", which(bad))
  nms
}

# carry a merged-cell label to the right (climate and land use label only the first
# column of each block)
lc13_fill_right <- function(x) {
  x <- trimws(as.character(x))
  x[!is.na(x) & !nzchar(x)] <- NA_character_
  for(i in seq_along(x)[-1L]) if(is.na(x[i])) x[i] <- x[i - 1L]
  x
}

# country sheet -> data.table with the label column as `name`. `9-marine
# eutrophication` carries a second country block to the right, its extra rows drop
# out with the empty labels of the first one.
lc13_table <- function(raw, hdr_row) {
  dt <- raw[-seq_len(hdr_row)]
  setnames(dt, make.unique(lc13_names(raw, hdr_row)))
  setnames(dt, 1L, "name")
  dt[, name := trimws(name)]
  dt[!is.na(name) & nzchar(name)]
}

# several sheets write a blank (" ") where a country has no CF, e.g. marine
# eutrophication for BFA/ECU/IDN/RUS and acidification for the Pacific islands.
lc13_num <- function(x) suppressWarnings(as.numeric(x))

# single value from a global fallback sheet
lc13_global <- function(path, sheet_pattern, row_pattern, col_pattern, what) {
  raw <- lc13_read_raw(path, lc13_sheet(path, sheet_pattern))
  hdr <- which(apply(raw, 1L, function(r) any(grepl(col_pattern, trimws(r), ignore.case = TRUE))))
  if(!length(hdr)) stop("No header row matching '", col_pattern, "' in ", what, ".")
  hdr <- hdr[1L]
  j <- lc13_col(lc13_names(raw, hdr), col_pattern, what)
  i <- grep(row_pattern, trimws(raw[[1L]]), ignore.case = TRUE)
  i <- i[i > hdr]
  if(length(i) != 1L) stop("Expected exactly one '", row_pattern, "' row in ", what, ".")
  as.numeric(raw[[j]][i])
}

# name -> iso3c, restrict to FABIO. RoW takes the file's own global CF, as for the v2
# CFs above; every other FABIO region without a CF in the source is left missing and
# becomes a zero at the na.rm = TRUE aggregation in 12_8, again as for v2.
lc13_to_iso <- function(dt, glo, label) {
  nm  <- unique(trimws(dt$name))
  iso <- suppressWarnings(countrycode::countrycode(nm, "country.name", "iso3c"))
  ovr <- match(nm, lc13_iso_override$name)
  iso[!is.na(ovr)] <- lc13_iso_override$iso3c[ovr[!is.na(ovr)]]
  
  dt <- copy(dt)
  dt[, iso3c := iso[match(trimws(name), nm)]]
  dt <- dt[iso3c %in% regions$iso3c & !is.na(cf)]
  
  if(anyDuplicated(dt, by = c("iso3c", "type"))) {
    stop("Two v1.3 country rows map onto the same FABIO region in ", label, ".")
  }
  
  rbind(dt[, .(iso3c, type, cf)], glo[, .(iso3c = "ROW", type, cf)])
}

## Land use (LC v1.3) ------------
# `CFs_land_Use_average.xlsx` only - the marginal workbook and the marginal sheets
# inside this one are ignored -> approach = "Average". Occupation and transformation
# are invariant on the certain/all axis, so only the time horizon is chosen here.
# Only occupation is needed currently: FORBIO uses standing-forest occupation CFs
# ("Intensive forestry" in v1.3, mirroring v2's "forest, intensive" flow).
lc13_lu_file <- paste0(path_lc13, lc13_needed["land_use"])

lc13_lu_map <- list(
  occupation = c("Intensive forestry" = lc13_pressure("forest, intensive")))
lc13_lu_sheets <- c(occupation = "^occupation average country")# ,  transf     = "^transf\\. avg country 100y")
# the country sheets carry no global row, the ecoregion sheets do ("World average")
lc13_lu_eco_sheets <- c(occupation = "^occupation average ecoregion") #, transf     = "^transf\\. avg ecoregion 100y")

lc13_read_lu <- function(sheet_pattern, map) {
  sh  <- lc13_sheet(lc13_lu_file, sheet_pattern)
  raw <- lc13_read_raw(lc13_lu_file, sh)
  hdr <- lc13_hdr_row(raw, "^(Country|eco_code)$", sh)
  # 3 header rows: the land use type (merged, labelling only its first column) over
  # Median / lower 95% / upper 95% per type. Only the median is used, the rest of the
  # pipeline carries no uncertainty either.
  lu_type <- lc13_fill_right(unlist(raw[hdr - 1L], use.names = FALSE))
  dt <- raw[-seq_len(hdr)]
  setnames(dt, make.unique(paste(lu_type, lc13_names(raw, hdr), sep = "|")))
  setnames(dt, 1L, "name")
  dt[, name := trimws(name)]
  dt <- melt(dt[!is.na(name) & nzchar(name)], id.vars = "name", variable.name = "key",
             value.name = "cf", variable.factor = FALSE)
  dt[, c("lu_type", "stat") := tstrsplit(key, "|", fixed = TRUE)]
  if(!all(names(map) %in% dt$lu_type)) {
    stop("Land use sheet '", sh, "' is missing: ",
         paste(setdiff(names(map), dt$lu_type), collapse = ", "), ".")
  }
  dt <- dt[lu_type %in% names(map) & stat == "Median"]
  dt[, .(name, type = unname(map[lu_type]), cf = lc13_num(cf))]
}

lc13_lu <- rbindlist(lapply(names(lc13_lu_sheets), function(sheet) {
  ctry <- lc13_read_lu(lc13_lu_sheets[[sheet]], lc13_lu_map[[sheet]])
  glo  <- lc13_read_lu(lc13_lu_eco_sheets[[sheet]], lc13_lu_map[[sheet]])
  glo  <- glo[name == "World average", .(type, cf)]
  if(!nrow(glo)) {
    stop("Land use: no 'World average' row on the ecoregion sheet for ", sheet, ".")
  }
  lc13_to_iso(ctry, glo, paste0("land use ", sheet))
}), use.names = TRUE)

# PDF-eq/m2 -> per ha, as above for v2
lc13_lu[, `:=` (cf = cf * 10000, realm = "Terrestrial", approach = "Average",
                cf_unit = "global PDF*y/ha")]

## Assemble, check, save ------------
lc13_keep <- c("iso3c", "type", "realm", "approach", "cf", "cf_unit")

lc13_country <- list(land_use       = lc13_lu)
lc13_country <- lapply(lc13_country, function(dt) dt[, ..lc13_keep])

# dry run of what 12_8 does with these objects, so a broken CF set fails here rather
# than silently becoming a 0 at the na.rm = TRUE aggregation
lc13_check <- rbindlist(lc13_country, idcol = TRUE, use.names = TRUE)
lc13_check[, `:=` (colname  = paste0("cf_", type, "_", tolower(realm), "_", .id, "_",
                                     tolower(approach)),
                   category = paste0(tolower(realm), "_", .id))]

lc13_categories <- c("terrestrial_land_use")
lc13_bad_cat <- setdiff(unique(lc13_check$category), lc13_categories)
if(length(lc13_bad_cat)) {
  stop("realm/.id combinations not in 12_8's impact_categories: ",
       paste(lc13_bad_cat, collapse = ", "), ".")
}

if(anyDuplicated(lc13_check, by = c("iso3c", "colname"))) {
  stop("More than one CF per iso3c and column - dcast in 12_8 would silently aggregate.")
}

lc13_wide <- dcast(lc13_check, iso3c ~ colname, value.var = "cf")
if(anyNA(lc13_wide[iso3c == "ROW"])) stop("No global CF for RoW after reshaping.")

saveRDS(lc13_country, "data/tidy/lc_impact_v13_country_level_tidy.rds")

rm(list = ls())
