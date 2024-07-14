library("tidyverse")

# Read files
regions <- fread("inst/regions.csv")
regions <- regions[forbio==TRUE]

carbon_cf <- fread("inst/cf_carbon_tidy.csv")
density_cf <-fread("inst/cf_density_tidy.csv")
carbon_fraction <- fread("inst/carbon_fraction.csv")


# Tables for manuscript ---------------------------------------------------------------------------------------------------

# Calculate continental average CF
carbon_cf <- merge(carbon_cf, regions[, .(area_code, continent)],
                   by = "area_code",
                   all.x = TRUE)
cf_cont <- carbon_cf %>%
  group_by(continent, com_code, item, cf_type, subcom_code, unit) %>%
  summarize(cf = mean(cf, na.rm = TRUE)) %>%
  ungroup()
setnames(cf_cont,c("continent"),c("area"))
setDT(cf_cont)
cf_cont <- cf_cont[!area=="ROW" & !is.na(area)]

carbon_cf <- merge(carbon_cf, cf_cont[, .(continent = area, com_code, cf_type, c_cf = cf, subcom_code)],
                   by = c("continent", "com_code", "cf_type", "subcom_code"), all.x = TRUE)
carbon_cf[, `:=`(area_code=NULL, area=NULL, cf=NULL)]
carbon_cf <- carbon_cf[!duplicated(carbon_cf), ]

# save
fwrite(carbon_cf, "output/carbon_cf_cont.csv")
