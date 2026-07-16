
library("data.table")
library("tidyverse")
source("R/01_tidy_functions.R")

regions <- fread("inst/regions.csv")
regions <- regions[forbio==TRUE]
products <- fread("inst/items.csv")


# CF CARBON -------------------------------------------------------------------------------------------------------------

cat("\nBuild CF carbon based on cf_pdensity, cf_wdensity and cf_shipping_weight.\n")

# Read basis file and select needed CFs
cf_raw <- fread("inst/cf_raw.csv")
cf_carbon_prep <- cf_raw[cf_type != "cf_use"]
cf_carbon_prep[, `:=`(source_code= NULL, source = NULL)]

# Set NAs for blank values in literature column
cf_carbon_prep$literature[cf_carbon_prep$literature == ""] <- NA


cat("\nStep 1: Fill out missing values for subitems of c01 industrial roundwood, coniferous and c02 non-coniferous.\n")

# Select items
cf_carbon_rw <- cf_carbon_prep[com_code %in% c("c01", "c02")]

# Build continental averages CF and apply where no country-specific value available
cf_carbon_rw  <- merge(cf_carbon_rw , regions[, .(area_code, continent)],
                       by = "area_code", all.x = TRUE)
cf_cont <- cf_carbon_rw %>%
  group_by(continent, com_code, subcom_code, item, subitem, cf_type, description, unit) %>%
  summarize(cf = mean(cf, na.rm = TRUE)) %>%
  ungroup()
setnames(cf_cont,c("continent"),c("area"))
setDT(cf_cont)
cf_cont <- cf_cont[!area=='ROW' & !is.na(area)]
cf_carbon_rw <- cf_carbon_rw[!is.na(area_code)]
cf_carbon_rw <- rbind(cf_carbon_rw, cf_cont, fill=TRUE)

cf_carbon_rw <- merge(cf_carbon_rw, cf_cont[, .(continent = area, com_code, subcom_code, cf_type, c_cf = cf)],
                      by = c("continent", "com_code", "subcom_code", "cf_type"), all.x = TRUE)
cf_carbon_rw[is.na(cf), `:=`(cf = c_cf, literature = "Continental average based on FAO, ITTO and United Nations (2020)")]
cf_carbon_rw[, `:=`(c_cf = NULL)]

# Apply world average CF where no continental average available
cf_wrld <- cf_cont %>% 
  group_by(com_code, subcom_code, cf_type) %>% 
  summarize(w_cf = mean(cf, na.rm = TRUE)) %>% 
  ungroup()
cf_carbon_rw <- merge(cf_carbon_rw, cf_wrld,
                      by = c("com_code", "subcom_code", "cf_type"), all.x = TRUE)
cf_carbon_rw[is.na(cf), `:=`(cf = w_cf, literature = "World average based on FAO, ITTO and United Nations (2020)")]
cf_carbon_rw[, `:=`(w_cf = NULL, continent = NULL)]
rm(cf_cont, cf_wrld)

# Update cf_carbon_prep
cf_carbon_prep <- cf_carbon_prep[com_code %nin% c("c01","c02")]
cf_carbon_rw <- cf_carbon_rw[is.na(literature), `:=`(literature = "Continental average based on FAO, ITTO and United Nations (2020)")]
cf_carbon_prep <- rbind(cf_carbon_prep, cf_carbon_rw, fill = TRUE)
rm(cf_carbon_rw)


cat("\nStep 2: Build (weighted) averages for c01 ind. roundwood coniferous and c02 non-coniferous.\n")

# Read file, first for c01 coniferous
share_irwc <- fread("inst/share_irwc.csv")

# Prepare structure to calculate weighted average CF
cf_average <- unique(cf_carbon_prep[com_code == "c01",
                                    .(area_code, area, com_code, item, unit, cf_type, description)])
cf_average[, `:=` (cf = NA, literature = NA)]
cf_average[, `:=`(cf = as.numeric(cf), literature = as.character(literature))]
cf_average <- merge(cf_average,
                    share_irwc[, .(area_code, area, com_code, item, c01_1_share, c01_2_share)],
                    by = c("area_code", "area", "com_code", "item"),all.x = TRUE)
cf_1 <- cf_carbon_prep[subcom_code == "c01_1"]
cf_1 <- cf_1 %>% rename(cf_1 = cf)
cf_2 <- cf_carbon_prep[subcom_code == "c01_2"]
cf_2 <- cf_2 %>% rename(cf_2 = cf)
cf_average <- merge(cf_average,
                    cf_1[, .(area_code, area, com_code, item, unit, cf_type, cf_1)],
                    by = c("area_code", "area", "com_code", "item", "unit", "cf_type"),
                    all.x = TRUE)
cf_average <- merge(cf_average,
                    cf_2[, .(area_code, area, com_code, item, unit, cf_type, cf_2)],
                    by = c("area_code", "area", "com_code", "item", "unit", "cf_type"),
                    all.x = TRUE)

# Calculate (weighted - if info available) average CF
cf_average[!is.na(cf_1) & !is.na(cf_2), 
           `:=`(cf = ((c01_1_share * cf_1 + c01_2_share * cf_2) / 100),
                literature = "Weighted average based on FAO, ITTO and United Nations (2020) and FAOSTAT (2022)")]
cf_average[is.na(c01_1_share) & is.na(c01_2_share) & !is.na(cf_1) & !is.na(cf_2),
           `:=`(cf = (cf_1 + cf_2)/2, literature = "Average based on FAO, ITTO and United Nations (2020)")]
cf_average[c01_1_share == "0" & c01_2_share == "0" & !is.na(cf_1) & !is.na(cf_2),
           `:=`(cf = (cf_1 + cf_2)/2, literature = "Average based on FAO, ITTO and United Nations (2020)")]
cf_average[is.na(cf) & is.na(cf_1), `:=`(cf = cf_2, literature = "Based on FAO, ITTO and United Nations (2020)")]
cf_average[is.na(cf) & is.na(cf_2), `:=`(cf = cf_1, literature = "Based on FAO, ITTO and United Nations (2020)")]
cf_average[, `:=`(c01_1_share = NULL, c01_2_share = NULL, cf_1 = NULL, cf_2 = NULL)]
rm(share_irwc, cf_1, cf_2)

# Update cf_carbon_prep
cf_carbon_prep <- rbind(cf_carbon_prep, cf_average, fill = TRUE)
rm(cf_average)

# Now read file for c02 ind. roundwood non-coniferous and prepare structure
share_irwnc <- fread("inst/share_irwnc.csv")
cf_average <- unique(cf_carbon_prep[com_code == "c02",
                                    .(area_code, area, com_code, item, unit, cf_type, description)])
cf_average[, `:=` (cf = NA, literature = NA)]
cf_average <- cf_average[, `:=`(cf = as.numeric(cf), literature = as.character(literature))]
cf_average <- merge(cf_average,
                    share_irwnc[, .(area_code, area, com_code, item, c02_1_share, c02_2_share)],
                    by = c("area_code", "area", "com_code", "item"), all.x = TRUE)
cf_1 <- cf_carbon_prep[subcom_code == "c02_1"]
cf_1 <- cf_1 %>% rename(cf_1 = cf)
cf_2 <- cf_carbon_prep[subcom_code == "c02_2"]
cf_2 <- cf_2 %>% rename(cf_2 = cf)
cf_average <- merge(cf_average,
                    cf_1[, .(area_code, area, com_code, item, unit, cf_type, cf_1)],
                    by = c("area_code", "area", "com_code", "item", "unit", "cf_type"),
                    all.x = TRUE)
cf_average <- merge(cf_average,
                    cf_2[, .(area_code, area, com_code, item, unit, cf_type, cf_2)],
                    by = c("area_code", "area", "com_code", "item", "unit", "cf_type"),
                    all.x = TRUE)

# Calculate (weighted - if info available) averages CFs
cf_average[!is.na(cf_1) & !is.na(cf_2)
           , `:=`(cf = ((c02_1_share * cf_1 + c02_2_share * cf_2) / (c02_1_share + c02_2_share)), 
                  literature = "Weighted average based on FAO, ITTO and United Nations (2020) and FAOSTAT (2022)")]
cf_average[c02_1_share==0 & c02_2_share==0 & !is.na(cf_1) & !is.na(cf_2),
           `:=`(cf = (cf_1 + cf_2)/2,
                literature = "Average based on FAO, ITTO and United Nations (2020)")]
cf_average[is.na(c02_1_share) & is.na(c02_2_share) & !is.na(cf_1) & !is.na(cf_2),
           `:=`(cf = (cf_1 + cf_2)/2,
                literature = "Average based on FAO, ITTO and United Nations (2020)")]
cf_average[is.na(cf_1), `:=`(cf = cf_2, literature = "Based on FAO, ITTO and United Nations (2020)")]
cf_average[is.na(cf_2), `:=`(cf = cf_1, literature = "Based on FAO, ITTO and United Nations (2020)")]
cf_average[, `:=`(c02_1_share = NULL, c02_2_share = NULL, cf_1 = NULL, cf_2 = NULL)]
rm(share_irwnc, cf_1, cf_2)

# Update cf_carbon_prep
cf_carbon_prep <- rbind(cf_carbon_prep, cf_average, fill = TRUE)
rm(cf_average)


cat("\nStep 3: Build weighted averages wood density CF for c03 wood fuel.\n")

# Read file
share_cnc <- fread("inst/share_cnc.csv")
share_cnc <- share_cnc[com_code=='c03']

# Remove outlier (Malaysia and ASIA, wood fuel nc density too high)
cf_carbon_prep[area %in% c("Malaysia", "ASI") & com_code=="c03" & subcom_code=="c03_nc" & cf_type=="cf_wdensity",
               `:=`(cf = NA, literature = NA)]

# Prepare structure to calculate weighted average CFs
cf_average <- unique(cf_carbon_prep[com_code=='c03' & cf_type =='cf_wdensity',
                                    .(area_code, area, com_code, item, unit, cf_type, description)])
cf_average[, `:=` (cf = NA, literature = NA)]
cf_average[, `:=`(cf = as.numeric(cf), literature = as.character(literature))]
cf_average <- merge(cf_average,
                    share_cnc[, .(area_code, area, com_code, item, c_share, nc_share)],
                    by = c("area_code", "area", "com_code", "item"),all.x = TRUE)
cf_c <- cf_carbon_prep[subcom_code=="c03_c"]
cf_c <- cf_c %>% rename(cf_c = cf)
cf_nc <- cf_carbon_prep[subcom_code=="c03_nc"]
cf_nc <- cf_nc %>% rename(cf_nc = cf)
cf_average <- merge(cf_average,
                    cf_c[, .(area_code, area, com_code, item, unit, cf_type, cf_c)],
                    by = c("area_code", "area", "com_code", "item", "unit", "cf_type"),
                    all.x = TRUE)
cf_average <- merge(cf_average,
                    cf_nc[, .(area_code, area, com_code, item, unit, cf_type, cf_nc)],
                    by = c("area_code", "area", "com_code", "item", "unit", "cf_type"),
                    all.x = TRUE)

# Include CFs from c01 and c02 for missing CF density of c03
cf_c01 <- cf_carbon_prep[com_code=="c01" & is.na(subcom_code)]
cf_c01 <- cf_c01 %>% rename(cf_c01 = cf)
cf_c02 <- cf_carbon_prep[com_code=="c02" & is.na(subcom_code)]
cf_c02 <- cf_c02 %>% rename(cf_c02 = cf)
cf_average <- merge(cf_average, cf_c01[, .(area, cf_c01)], by = c("area"), all.x = TRUE)
cf_average <- merge(cf_average, cf_c02[, .(area, cf_c02)], by = c("area"), all.x = TRUE)
rm(cf_c, cf_nc, cf_c01, cf_c02, share_cnc)

# Calculate (weighted - if info available) average CFs
cf_average[!is.na(c_share) & !is.na(nc_share) & !is.na(cf_c) & !is.na(cf_nc),
           `:=`(cf = (c_share * cf_c + nc_share * cf_nc) / 100, 
                literature = "Weighted average based on FAO, ITTO and United Nations (2020) and FAOSTAT (2022)")]
cf_average[!is.na(c_share) & !is.na(nc_share) & is.na(cf_c) & is.na(cf_nc),
           `:=`(cf = (c_share * cf_c01 + nc_share * cf_c02) / 100, 
                literature = "Weighted average of c01 and c02, based on FAO, ITTO and United Nations (2020) and FAOSTAT (2022)")]
cf_average[is.na(c_share) & is.na(nc_share) & !is.na(cf_nc) & !is.na(cf_c),
           `:=`(cf = (cf_nc + cf_c)/2, 
                literature = "Average based on FAO, ITTO and United Nations (2020)")]
cf_average[c_share==0 & nc_share==0 & is.na(cf_nc) & is.na(cf_c),
           `:=`(cf = (cf_c01 + cf_c02)/2, 
                literature = "Average of c01 and c02, based on FAO, ITTO and United Nations (2020)")]
cf_average[is.na(c_share) & is.na(nc_share) & is.na(cf_nc) & is.na(cf_c),
           `:=`(cf = (cf_c01 + cf_c02)/2, 
                literature = "Average of c01 and c02, based on FAO, ITTO and United Nations (2020)")]
cf_average[is.na(cf_nc) & !is.na(cf_c) & !is.na(nc_share) & !is.na(c_share),
           `:=`(cf = (c_share * cf_c + nc_share * cf_c02) / 100,
                literature = "Weighted average incl. c02, based on FAO, ITTO and United Nations (2020) and FAOSTAT (2022)")]
cf_average[, `:=`(c_share = NULL, nc_share = NULL, cf_c = NULL, cf_nc = NULL, cf_c01 = NULL, cf_c02 = NULL)]

# Update cf_carbon_prep
cf_carbon_prep <- cf_carbon_prep[!(com_code=="c03" & cf_type=="cf_wdensity")]
cf_carbon_prep <- rbind(cf_carbon_prep, cf_average, fill = TRUE)
rm(cf_average)


cat("\nStep 4: Build weighted average shipping weight CFs for c03 wood fuel, c06 veneer sheets and c07 plywood.\n")

# Read file
share_cnc <- fread("inst/share_cnc.csv")

# Prepare structure to calculate weighted average CFs
cf_average <- unique(cf_carbon_prep[com_code %in% c("c03", "c06", "c07") & cf_type=="cf_shipping_weight",
                                    .(area_code, area, com_code, item, unit, description, cf_type)])
cf_average[, `:=` (cf = NA, literature = NA)]
cf_average[, `:=` (cf = as.numeric(cf), literature = as.character(literature))]
cf_average <- merge(cf_average,
                    share_cnc[, .(area_code, area, com_code, item, c_share, nc_share)],
                    by = c("area_code", "area", "com_code", "item"),all.x = TRUE)
cf_c <- cf_carbon_prep[subcom_code %in% c("c03_c","c06_c","c07_c")]
cf_c <- cf_c %>% rename(cf_c = cf)
cf_nc <- cf_carbon_prep[subcom_code %in% c("c03_c","c06_nc","c07_nc")]
cf_nc <- cf_nc %>% rename(cf_nc = cf)

cf_average <- merge(cf_average,
                    cf_c[, .(area_code, area, com_code, item, unit, cf_type, cf_c)],
                    by = c("area_code", "area", "com_code", "item", "unit", "cf_type"),
                    all.x = TRUE)
cf_average <- merge(cf_average,
                    cf_nc[, .(area_code, area, com_code, item, unit, cf_type, cf_nc)],
                    by = c("area_code", "area", "com_code", "item", "unit", "cf_type"),
                    all.x = TRUE)

# Calculate (weighted - if info is available) average CFs
cf_average[!is.na(c_share) & !is.na(nc_share) & !is.na(cf_c) & !is.na(cf_nc) ,
           `:=`(cf = (c_share * cf_c + nc_share * cf_nc) / 100,
                literature = "Weighted average based on FAO, ITTO and United Nations (2020) and FAOSTAT (2022)")]
cf_average[is.na(c_share) & !is.na(nc_share) & is.na(cf_c) & !is.na(cf_nc) ,
           `:=`(cf = cf_nc,
                literature = "Weighted average based on FAO, ITTO and United Nations (2020) and FAOSTAT (2022)")]
cf_average[is.na(c_share) & is.na(nc_share) & !is.na(cf_nc) & !is.na(cf_c),
           `:=`(cf = (cf_nc + cf_c)/2, literature = "Average based on FAO, ITTO and United Nations (2020)")]
cf_average[!is.na(c_share) & !is.na(nc_share) & !is.na(cf_c) & is.na(cf_nc),
           `:=`(cf = cf_c, literature = "Based on FAO, ITTO and United Nations (2020)")]
cf_average[!is.na(c_share) & !is.na(nc_share) & is.na(cf_c) & !is.na(cf_nc),
           `:=`(cf = cf_nc, literature = "Based on FAO, ITTO and United Nations (2020)")]
cf_average[is.na(c_share) & is.na(nc_share) & !is.na(cf_c) & is.na(cf_nc),
           `:=`(cf = cf_c, literature = "Based on FAO, ITTO and United Nations (2020)")]
cf_average[, `:=`(c_share = NULL, nc_share = NULL, cf_c = NULL, cf_nc = NULL)]
rm(share_cnc, cf_c, cf_nc)

# Recalculate continental average (due to new weighted countries' averages) CFs
cf_average <- merge(cf_average, regions[, .(area_code, continent)],
                    by = "area_code",
                    all.x = TRUE)
cf_cont <- cf_average %>%
  group_by(continent, com_code, item, cf_type, unit) %>%
  summarize(cf = mean(cf, na.rm = TRUE)) %>%
  ungroup()
setnames(cf_cont,c("continent"),c("area"))
setDT(cf_cont)
cf_cont <- cf_cont[!area=='ROW' & !is.na(area)]
cf_average <- cf_average[!is.na(area_code)]
cf_average <- rbind(cf_average, cf_cont, fill=TRUE)

# Apply continental average CF where no country-specific value available
cf_average <- merge(cf_average, cf_cont[, .(continent = area, com_code, cf_type, c_cf = cf)],
                    by = c("continent", "com_code", "cf_type"), all.x = TRUE)
cf_average[is.na(cf), `:=`(cf = c_cf, literature = "Continental average based on FAO, ITTO and United Nations (2020)")]
cf_average[, `:=`(c_cf = NULL)]

# Apply world average CF where no continental average available
cf_wrld <- cf_cont %>% 
  group_by(com_code, cf_type) %>% 
  summarize(w_cf = mean(cf, na.rm = TRUE)) %>% 
  ungroup()
cf_average <- merge(cf_average, cf_wrld,
                    by = c("com_code", "cf_type"), all.x = TRUE)
cf_average[is.na(cf), `:=`(cf = w_cf, literature = "World average based on FAO, ITTO and United Nations (2020)")]
cf_average[, `:=`(w_cf = NULL, continent = NULL)]
rm(cf_cont, cf_wrld)

# Update cf_carbon_prep
cf_average <- cf_average[is.na(literature), `:=`(literature = "Continental average based on FAO, ITTO and United Nations (2020)")]
cf_average <- cf_average[is.na(description) & com_code=='c03', `:=`(description = "typical shipping weight")]
cf_average <- cf_average[is.na(description) & com_code %in% c("c06", "c07"), `:=`(description = "average panel shipping weight")]
cf_carbon_prep <- cf_carbon_prep[!(com_code %in% c("c03", "c06", "c07") & cf_type=="cf_shipping_weight")]
cf_carbon_prep <- rbind(cf_carbon_prep, cf_average, fill = TRUE)
rm(cf_average, cf_raw)


cat("\nStep 5: Build weighted average CFs for c08 fibreboard.\n")

# --- 1. Load and Prepare Data ---
share_fb <- fread("inst/share_fb_tidy.csv")
cf_raw   <- fread("inst/cf_raw.csv")

# Ensure regions are mapped to both tables
# This is crucial so that countries missing in cf_raw still have a continent assigned in share_fb
geo_map  <- regions[, .(area_code, continent)]
cf_raw   <- merge(cf_raw, geo_map, by = "area_code", all.x = TRUE)
share_fb <- merge(share_fb, geo_map, by = "area_code", all.x = TRUE)

# --- 2. Calculate Averages (Hierarchical) ---
# Continental averages
continental_cf_avg <- cf_raw[!is.na(continent), .(
  cf_avg = mean(cf, na.rm = TRUE)
), by = .(continent, com_code, item, subcom_code, subitem, unit, cf_type)]

# Global averages (Fallback for the Fallback)
global_cf_avg <- cf_raw[, .(
  cf_global = mean(cf, na.rm = TRUE)
), by = .(com_code, item, subcom_code, subitem, unit, cf_type)]

# Fill Continental gaps with Global
continental_cf_avg[global_cf_avg, 
                   cf_avg := fcoalesce(cf_avg, i.cf_global), 
                   on = .(com_code, item, subcom_code, subitem, unit, cf_type)]

# --- 3. Update cf_raw (Fill Country Gaps) ---
cf_raw[continental_cf_avg, 
       cf := fcoalesce(cf, i.cf_avg), 
       on = .(continent, com_code, item, subcom_code, subitem, unit, cf_type)]

# --- 4. Prepare Wide Reference Tables ---
# Table A: Specific Area Codes
cf_wide_area <- dcast(
  cf_raw[com_code == "c08" & unit == "kg/m3" & !is.na(area_code)], 
  area_code ~ subcom_code, value.var = "cf"
)
setnames(cf_wide_area, c("c08_1", "c08_2", "c08_3"), c("cf_1", "cf_2", "cf_3"))

# Table B: Continental Averages (for those 14+ missing countries)
cf_wide_cont <- dcast(
  continental_cf_avg[com_code == "c08" & unit == "kg/m3"], 
  continent ~ subcom_code, value.var = "cf_avg"
)
setnames(cf_wide_cont, c("c08_1", "c08_2", "c08_3"), c("c_cf_1", "c_cf_2", "c_cf_3"))

# --- 5. Final Update share_fb ---
share_fb[, c("cf_1", "cf_2", "cf_3") := NA_real_]

# Step A: Update by Area Code (Overwrites with specific country data where available)
share_fb[cf_wide_area, `:=`(
  cf_1 = i.cf_1,
  cf_2 = i.cf_2,
  cf_3 = i.cf_3
), on = .(area_code)]

# Step B: Update by Continent (Only for rows that are still NA or for your specific list)
# Using fcoalesce here ensures we don't overwrite the good data we just put in
share_fb[cf_wide_cont, `:=`(
  cf_1 = fcoalesce(cf_1, i.c_cf_1),
  cf_2 = fcoalesce(cf_2, i.c_cf_2),
  cf_3 = fcoalesce(cf_3, i.c_cf_3)
), on = .(continent)]

# Optional: Clean up
share_fb[, continent := NULL]



# --- 1. Prepare Structure ---
# Using .() is the shorthand for list()
cf_average <- unique(cf_carbon_prep[com_code == "c08" & !is.na(area_code) & unit == "kg/m3",
                                    .(area_code, area, com_code, item, unit, description, cf_type)])
# Merge with shares and CFs
cf_average <- merge(cf_average, share_fb, 
                    by = c("area_code", "area", "com_code", "item"), all = TRUE)

# --- 2. Calculate Weighted Average ---
# We calculate the numerator and denominator separately to handle NAs gracefully
cf_average[, `:=`(
  # Sum of (Share * CF) for all 3 categories
  num = rowSums(.SD[, .(c08_1_share * cf_1, c08_2_share * cf_2, c08_3_share * cf_3)], na.rm = TRUE),
  # Sum of Shares for which we actually had a CF value
  den = rowSums(.SD[, .(
    if (exists("cf_1")) c08_1_share * !is.na(cf_1) else 0,
    if (exists("cf_2")) c08_2_share * !is.na(cf_2) else 0,
    if (exists("cf_3")) c08_3_share * !is.na(cf_3) else 0
  )], na.rm = TRUE)
)]
# Assign weighted average
cf_average[den > 0, `:=`(
  cf = num / den,
  literature = "Weighted average based on FAO, ITTO and United Nations (2020) and FAOSTAT (2022)"
)]

# --- 3. Fallback: Simple Average (if shares are missing) ---
# If cf is still NA but we have the individual CFs, take a simple mean
cf_cols <- c("cf_1", "cf_2", "cf_3")
cf_average[is.na(cf), `:=`(
  cf = rowMeans(.SD, na.rm = TRUE),
  literature = "Average based on FAO, ITTO and United Nations (2020)"
), .SDcols = cf_cols]

# --- 4. Cleanup ---
cf_average[, c("num", "den", "c08_1_share", "c08_2_share", "c08_3_share", "cf_1", "cf_2", "cf_3") := NULL]
rm(share_fb)



# Recalculate continental average CFs and apply where no country-specific value available
# 0. Fill in the missing metadata for Fibreboard rows that are 'empty'
cf_average[com_code == "c08" & is.na(unit), `:=`(
  unit = "kg/m3",
  cf_type = "cf_pdensity",
  description = "product basic density"
)]

# 1. Ensure continent is present
if(!"continent" %in% names(cf_average)) {
  cf_average[regions, continent := i.continent, on = .(area_code)]
}

# 2. Calculate Continental Fallbacks (Pure data.table)
cf_cont <- cf_average[!is.na(cf), .(
  c_cf = mean(cf, na.rm = TRUE)
), by = .(continent, com_code, item, cf_type, unit)]

# 3. Calculate World Fallbacks
cf_wrld <- cf_cont[, .(
  w_cf = mean(c_cf, na.rm = TRUE)
), by = .(com_code, item, cf_type, unit)]

# 4. Apply Continental Fallback
cf_average[cf_cont, `:=`(
  # Update literature ONLY if cf is currently NA and we have a continental value to plug in
  literature = ifelse(is.na(cf) & !is.na(i.c_cf), 
                      "Continental average based on FAO, ITTO and United Nations (2020)", 
                      literature),
  
  # Fill the CF gaps
  cf = fcoalesce(cf, i.c_cf)
), 
on = .(continent, com_code, item, cf_type, unit)
]

# 5. Apply World Fallback
cf_average[cf_wrld, `:=`(
  # If cf is NA, take the world value
  cf = fcoalesce(cf, i.w_cf),
  
  # If cf was NA (and is now being filled), update the literature
  literature = ifelse(is.na(cf), 
                      "World average based on FAO, ITTO and United Nations (2020)", 
                      literature)
), 
on = .(com_code, item, cf_type, unit)
]

# 6. Final Cleanup
cf_average[, continent := NULL] # Remove helper column
rm(cf_cont, cf_wrld)



# Put in right order and update cf_carbon_prep
cf_carbon_prep <- cf_carbon_prep[com_code != "c08"]
cf_carbon_prep <- rbind(cf_carbon_prep, cf_average, fill = TRUE)
rm(cf_average)



cat("\nStep 6: Build averages of c18 wood residues subitems.\n")

cf_residues <- cf_carbon_prep[com_code == "c18"]

# Prepare structure to calculate average CFs
cf_average <- unique(cf_residues[subcom_code == "c18_1",
                                 .(area_code, area, com_code, item, subcom_code = NA, subitem = NA, 
                                   unit, description, cf_type, cf)])
cf_average <- merge(cf_average,
                    cf_residues[subcom_code == "c18_2", .(area_code, area, cf_type, cf)],
                    by = c("area_code", "area", "cf_type"))
cf_average[, `:=` (cf = NA, literature = NA)]
cf_average <- cf_average[, `:=`(cf = as.numeric(cf), literature = as.character(literature))]

# Calculate average CFs
cf_average[!is.na(cf.x) & !is.na(cf.y),
           `:=`(cf = (cf.x + cf.y)/2, 
                literature = "Average based on FAO, ITTO and United Nations (2020)")]
cf_average[!is.na(cf.x) & is.na(cf.y),
           `:=`(cf = cf.x, literature = "FAO, ITTO and United Nations (2020)")]
cf_average[is.na(cf.x) & !is.na(cf.y),
           `:=`(cf = cf.y, literature = "FAO, ITTO and United Nations (2020)")]

# Recalculate continental average CFs and apply where no country-specific value available
cf_average <- merge(cf_average, regions[, .(area_code, continent)],
                    by = "area_code",
                    all.x = TRUE)
cf_cont <- cf_average %>%
  group_by(continent, com_code, item, cf_type, unit) %>%
  summarize(cf = mean(cf, na.rm = TRUE)) %>%
  ungroup()
setnames(cf_cont,c("continent"),c("area"))
setDT(cf_cont)
cf_cont <- cf_cont[!area=='ROW' & !is.na(area)]
cf_average <- cf_average[!is.na(area_code)]
cf_average <- rbind(cf_average, cf_cont, fill=TRUE)

cf_average <- merge(cf_average, cf_cont[, .(continent = area, com_code, cf_type, c_cf = cf)],
                    by = c("continent", "com_code", "cf_type"), all.x = TRUE)
cf_average[is.na(cf), `:=`(cf = c_cf, literature = "Continental average based on FAO, ITTO and United Nations (2020)")]
cf_average[, `:=`(c_cf = NULL)]

# Apply world average CF where no continental average available
cf_wrld <- cf_cont %>% 
  group_by(com_code, cf_type) %>% 
  summarize(w_cf = mean(cf, na.rm = TRUE)) %>% 
  ungroup()
cf_average <- merge(cf_average, cf_wrld,
                    by = c("com_code", "cf_type"), all.x = TRUE)
cf_average[is.na(cf), `:=`(cf = w_cf, literature = "World average based on FAO, ITTO and United Nations (2020)")]
cf_average[cf== "NaN", `:=`(cf = w_cf, literature = "World average based on FAO, ITTO and United Nations (2020)")]
cf_average[, `:=`(w_cf = NULL, continent = NULL, cf.x = NULL, cf.y = NULL)]
cf_average <- cf_average[is.na(literature), `:=`(literature = "Continental average based on FAO, ITTO and United Nations (2020)")]
cf_average <- cf_average[unit == "mt/odmt" , `:=`(description = "average delivered tonne/odmt")]
cf_average <- cf_average[unit == "m3sw/odmt", `:=`(description = "green swe to oven-dry tonne")]

rm(cf_cont, cf_wrld)

# Update cf_carbon_prep
cf_carbon_prep <- cf_carbon_prep[com_code != "c18"]
cf_carbon_prep <- rbind(cf_carbon_prep, cf_average, fill = TRUE)
rm(cf_residues, cf_average)


cat("\nStep 7: Tidy the rest of cf_carbon_prep.\n")

cf_carbon_NA <- cf_carbon_prep[com_code %in% c("c04", "c05", "c09", "c10", "c17")]

# Calculate continental average CFs
cf_carbon_NA <- merge(cf_carbon_NA, regions[, .(area_code, continent)],
                      by = "area_code",
                      all.x = TRUE)
cf_cont <- cf_carbon_NA %>%
  group_by(continent, com_code, item, cf_type, subcom_code, unit) %>%
  summarize(cf = mean(cf, na.rm = TRUE)) %>%
  ungroup()
setnames(cf_cont,c("continent"),c("area"))
setDT(cf_cont)
cf_cont <- cf_cont[!area=='ROW' & !is.na(area)]

# Apply continental average CF where no country-specific value available
cf_carbon_NA <- merge(cf_carbon_NA, cf_cont[, .(continent = area, com_code, cf_type, c_cf = cf, subcom_code)],
                      by = c("continent", "com_code", "cf_type", "subcom_code"), all.x = TRUE)
cf_carbon_NA[is.na(cf), `:=`(cf = c_cf, literature = "Continental average based on FAO, ITTO and United Nations (2020)")]
cf_carbon_NA[, `:=`(c_cf = NULL)]

# Apply world average CF where no continental average available
cf_wrld <- cf_cont %>% 
  group_by(com_code, cf_type, subcom_code) %>% 
  summarize(w_cf = mean(cf, na.rm = TRUE)) %>% 
  ungroup()
cf_carbon_NA <- merge(cf_carbon_NA, cf_wrld,
                      by = c("com_code", "cf_type", "subcom_code"), all.x = TRUE)
cf_carbon_NA[is.na(cf), `:=`(cf = w_cf, literature = "World average based on FAO, ITTO and United Nations (2020)")]
cf_carbon_NA[, `:=`(w_cf = NULL, continent = NULL)]
rm(cf_cont, cf_wrld)

# Update cf_carbon_prep
cf_carbon_prep <- cf_carbon_prep[com_code %nin% c("c04", "c05", "c09", "c10", "c17")]
cf_carbon_prep <- rbind(cf_carbon_prep, cf_carbon_NA)
rm(cf_carbon_NA)

# Put in order and make units consistent
cf_carbon_prep <- cf_carbon_prep[order(cf_carbon_prep$com_code, cf_carbon_prep$area_code),]
cf_carbon_prep[unit %in% c("kg/m3", "kg/m3sw"), cf := cf / 1000]
cf_carbon_prep[unit == "kg/m3", `:=` (unit = "tonne/m3")]
cf_carbon_prep[unit == "kg/m3sw", `:=` (unit = "tonne/m3sw")]

# Side step for BTD: Write cf file for converting (bilateral data) from tonnes to volume
cf_btd <- cf_carbon_prep[com_code %in% c("c03", "c09", "c10") 
                         & cf_type %in% c("cf_shipping_weight", "cf_pdensity")]
cf_btd <- cf_btd[com_code %in% c("c09", "c10"), `:=` (cf = 1 / cf)]
cf_btd <- cf_btd[com_code %in% c("c09", "c10"), `:=` (unit = "m3/tonne")]
cf_btd <- cf_btd[, `:=`(subitem = NULL, subcom_code = NULL)]

cf_residues <- unique(cf_carbon_prep[com_code == "c18" & cf_type == "cf_wdensity",
                                     .(area_code, area, com_code, item, cf, cf_type, description)])
cf_residues <- merge(cf_residues,
                     cf_carbon_prep[com_code == "c18" & cf_type == "cf_pdensity", .(area_code, area, cf)],
                     by = c("area_code", "area"))
cf_residues[, `:=` (unit = "m3/tonne", cf = NA, literature = NA)]
cf_residues <- cf_residues[, `:=`(cf = as.numeric(cf), literature = as.character(literature))]
cf_residues[,`:=`(cf = cf.x/cf.y, literature = "Based on FAO, ITTO and United Nations (2020)")]
cf_residues[,`:=`(cf.x = NULL, cf.y = NULL)]

cf_btd <- rbind(cf_btd, cf_residues, fill = TRUE)
cf_btd <- cf_btd[!is.na(area_code)]

fwrite(cf_btd, "inst/cf_btd_tidy.csv")
rm(cf_residues, cf_btd)


cat("\nStep 8: Build wood basic density based on their shipping weight.\n")

# Build structure to calculate wbd
wbd <- cf_carbon_prep[com_code %in% c("c04", "c05", "c06", "c07")]
wbd <- wbd[!is.na(area_code)]


# Calculate basic density with assummption 
# and item-specific shrinkage based on examples in FAO, ITTO and United Nations, 2020: 11)
# and moisture content based on same and Einsenmenger et al. (2011)

wbd[com_code %in% c("c04"), `:=`(cf = cf * (100 - 10) / (100 + 15))]
wbd[com_code %in% c("c05"), `:=`(cf = cf * (100 - 15) / (100 + 15))]
wbd[com_code %in% c("c06", "c07"), `:=`(cf = cf * (100 - 10) / (100 + 15))]

wbd <- wbd[, `:=` (cf_type = "cf_wdensity", 
                   description = "wood basic density", 
                   literature = "Based on FAO, ITTO, United Nations (2020), Eisenmenger et al (2011) and own assumption")]

# Update cf_carbon_prep
cf_carbon_prep <- cf_carbon_prep[com_code %nin% c("c04", "c05", "c06", "c07")]
cf_carbon_prep <- rbind(cf_carbon_prep, wbd, fill = TRUE)
rm(wbd)

cf_carbon_prep <- cf_carbon_prep[order(cf_carbon_prep$com_code, cf_carbon_prep$area_code),]


cat("\nStep 9: Complete with missing items.\n")

# Add missing items c11a, c11b, c11c, c11d, c12, c13, c15, c16, c19, c20
# There are reported in tonnes. Assumption: 10% mc (based on IPCC 2019)
# Therefore add 0.9 as density (oven dry mass over air dry mass)

missing_items <- products[unit == "tonnes"]
cf_missing <- data.table(expand.grid(area_code = c(regions$area_code), 
                                     com_code = unique(missing_items$com_code)))
cf_missing[, `:=`(area = regions$area[match(cf_missing$area_code, regions$area_code)],
                  item = products$item[match(cf_missing$com_code, products$com_code)])]
cf_missing <- cf_missing[, `:=`(unit = "tonne/tonne",
                                cf = "0.9",
                                cf_type = "cf_density",
                                description = "oven dry mass over air dry mass",
                                literature = "IPCC (2019)")]

# Update cf_carbon_prep
cf_carbon_prep <- rbind(cf_carbon_prep, cf_missing, fill = TRUE)
cf_carbon_prep <- cf_carbon_prep[order(cf_carbon_prep$com_code, cf_carbon_prep$area_code),]

rm(missing_items, cf_missing)

# Write density_prep
cf_density <- cf_carbon_prep[cf_type %in% c("cf_wdensity", "cf_pdensity", "cf_density")]
cf_density <- cf_density[com_code %nin% c("c17","c18") | cf_type != "cf_pdensity"]
cf_density <- cf_density[, `:=`(cf = as.numeric(cf))]
cf_density <- cf_density[com_code %in% c("c17","c18"), `:=` (cf = 1/cf)]
cf_density <- cf_density[com_code %in% c("c17","c18"), `:=`(unit = "odmt/m3sw")]
cf_density <- cf_density[com_code %in% c("c17","c18"), `:=`(cf = cf / 2.65, unit = "odmt/m3p")]

cf_density <- cf_density[!is.na(area_code)]
cf_density <- unique(cf_density)
fwrite(cf_density, "inst/cf_density_tidy.csv")

rm(cf_carbon_prep, cf_density)


cat("\nStep 10: Building CF carbon.\n")

# Upload files
cf_density <- fread("inst/cf_density_tidy.csv")
carbon_fraction <- fread("inst/carbon_fraction.csv")

# Merge with density factors
cf_carbon <- merge(cf_density, carbon_fraction[, .(com_code, subcom_code, carbon_fraction, carbon_cf, source)],
                   by = c("com_code", "subcom_code"),
                   all.x = TRUE)

# Use CF carbon if available
cf_carbon <- cf_carbon[!is.na(carbon_cf), `:=`(unit = "tC/tonne", cf = carbon_cf,
                                               description = "carbon conversion factor per air dry mass",
                                               literature = source)]

# For the rest, multiply density with carbon fraction
cf_carbon <- cf_carbon[is.na(carbon_cf), `:=`(unit = "tC/m3", cf = cf * carbon_fraction,
                                              description = "carbon conversion factor per air dry volumen",
                                              literature = source)]

# Tidy and save
cf_carbon <- cf_carbon[, .(area_code, area, com_code, item, subcom_code, subitem, year, unit, cf, cf_type = "cf_carbon",
                           description, literature, carbon_fraction = NULL, carbon_cf = NULL, source = NULL)]
cf_carbon <- cf_carbon[order(cf_carbon$com_code, cf_carbon$area_code),]
fwrite(cf_carbon, "inst/cf_carbon_tidy.csv")

