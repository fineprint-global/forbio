
# Trade -----------------------------------------------------------------
library(data.table)
library(tidyverse)
source("R/00_prep_functions.R")
path_trade <- "/mnt/nfs_fineprint/tmp/baci/"



# BACI ------------------------------------------------------------------

# define baci hs versions and data version to be downloaded
yrs <- c("92","96","02","07","12","17","22")
version <- "V202501"

name <- paste0("baci_hs", yrs)
files <- setNames(paste0("BACI_HS", yrs, "_", version, ".zip"), name)

# Link to the files
link <- "https://www.cepii.fr/DATA_DOWNLOAD/baci/data/"



# Download -----------------------------------------------------------------

options(timeout = max(600, getOption("timeout")))
fa_dl(file = files, link = link, path = path_trade)



# Extract ------------------------------------------------------------------

for(file in 1:length(files)){
  file <- files[file]
  
  # Files to extract from the ZIP archives
  extr <- unzip(paste0(path_trade, file), list = TRUE)[[1]]
  extr <- extr[grepl("BACI", extr)]
  
  name <- names(file)
  col_types <- rep(list(c("integer", "integer", "integer", "integer",
                          "numeric", "numeric")), length(extr))
  fa_extract(path_in = path_trade, files = file, path_out = path_trade,
             name = name, extr = extr, col_types = col_types, stack = TRUE)
}



# Read data ------------------------------------------------------------

# baci92 <- readRDS(paste0(path_trade, names(files[1]), ".rds"))
# baci96 <- readRDS(paste0(path_trade, names(files[2]), ".rds"))
# baci02 <- readRDS(paste0(path_trade, names(files[3]), ".rds"))
# baci07 <- readRDS(paste0(path_trade, names(files[4]), ".rds"))
# baci12 <- readRDS(paste0(path_trade, names(files[5]), ".rds"))
# baci17 <- readRDS(paste0(path_trade, names(files[6]), ".rds"))
# baci22 <- readRDS(paste0(path_trade, names(files[7]), ".rds"))

baci <- lapply(names(files), function(nm) {
  readRDS(file.path(path_trade, paste0(nm, ".rds")))
})
names(baci) <- names(files)



# Select products ------------------------------------------------------------

country_codes <- fread(paste0(path_trade, "country_codes_V202501.csv"))

conc <- fread("inst/conc_hs_forbio.csv")
setDT(conc)

# Prepare prefix ranges only once
conc[, prefix := gsub("\\.", "", code)]
conc[, digits := nchar(prefix)]
conc[, base := as.integer(prefix) * 10^(6 - digits)]
conc[, upper := base + (10^(6 - digits)) - 1]

# Split by version
conc_split <- split(conc, by = "version")

result_list <- list()

for (v in names(conc_split)) {
  print(v)
  
  tab_name <- paste0("baci_", v)
  if (!tab_name %in% names(baci)) next
  
  dt <- baci[[tab_name]]
  setDT(dt)
  
  conc_v <- conc_split[[v]]
  # setnames(conc_v, "code", "k")
  
  # Reduce search space early by min–max year for this version
  year_min <- min(conc_v$start)
  year_max <- max(conc_v$end)
  
  dt <- dt[t >= year_min & t <= year_max]
  
  # Efficient many-to-many range filtering
  # data.table non-equi join
  dt[, chapter := as.integer(substr(k, 1, 2))]
  conc_v[, chapter := as.integer(substr(base, 1, 2))]
  
  # Split the concordance table (conc_v)
  conc_v_wide <- conc_v[base != upper]
  conc_v_single <- conc_v[base == upper]
  
  # Join Wide Ranges using the Chapter Equi-Join
  res_wide <- dt[
    conc_v_wide,
    # Join on the Chapter code (equi-join)
    on = .(chapter),
    nomatch = 0L,
    allow.cartesian = TRUE
  ]
  
  # Join Single-Point Ranges using the Non-Equi Join
  # Filter dt to exclude codes already matched in res_wide (optional, but safe)
  dt_remaining <- dt[! (chapter %in% conc_v_wide$chapter)] 
  conc_v_single <- conc_v_single[!(chapter %in% conc_v_wide$chapter)] # Also filter conc_v
  
  res_single <- dt_remaining[
    conc_v_single,
    # Join on the full 6-digit code range (non-equi join)
    on = .(k >= base, k <= upper), 
    nomatch = 0L,
    allow.cartesian = TRUE
  ]
  
  # Combine Results and Select Final Columns
  res <- rbindlist(list(res_wide, res_single), use.names = TRUE, fill = TRUE)
  
  # Select and format the final columns
  res <- res[, .(t, i, j, k, v, q, com_code, item, wood_content, version)]
  
  result_list[[v]] <- res
}

baci_selected <- rbindlist(result_list, fill = TRUE)

saveRDS(baci_selected, paste0("input/", "baci_sel.rds"))




# # data22 <- baci22[(k %like% "^44072." | k %like% "^44079.") & t == 2022,]
# data22 <- baci22[k %like% "^48...." & t == 2022,]
# data22 <- data22 %>% group_by(i, k) %>% summarise(q = round(sum(q, na.rm = T))) %>% spread(k, q)
# 
# data92 <- baci92[k %like% "^9406.." & t == 2022,]
# data92 <- data92 %>% group_by(i, k) %>% summarise(q = round(sum(q, na.rm = T))) %>% spread(k, q)
# 
# data <- merge(data92, data22, by="i", all = TRUE, suffixes = c(".92", ".22"))
# data <- merge(data, country_codes, by.x="i", by.y="country_code", all.x = TRUE)
# fwrite(data, "comparison_hs92_hs22.csv")


# # Select wood fuel, residues, charcoal, particle board, recovered paper, pulps
# # baci92_sel <- baci92[grep("^(440[1-2].0|441010|470[1-7]..)", baci92$k), ]
# baci92_sel <- baci92[
#   grep(
#     paste(
#       items$baci_code[!is.na(items$version92) & items$version92==92], 
#       collapse = "|"
#       ),
#     baci92$k), 
#   ]
# 
# # Filter years
# baci92_sel[, version12 := items$version12[match(baci92_sel$k, items$baci_code)]]
# baci92_sel <- baci92_sel[(is.na(version12) & t < 2012) | !is.na(version12)]
# 
# # Select wood fuel, residues, charcoal, particle board, OSB, pulps
# # baci12_sel <- baci12[grep("^(440[1,2][3,9].|44101.|4706[2,3]0)", baci12$k), ]
# baci12_sel <- baci12[grep(paste(items$baci_code[!is.na(items$version12) & 
#   items$version12==12], collapse = "|"), baci12$k), ]
# 
# baci_sel <- rbind(baci92_sel[, .(t,i,j,k,v,q)], 
#                   baci12_sel[, .(t,i,j,k,v,q)])
# 
# saveRDS(baci_sel, paste0(path_trade, "baci_sel.rds"))