library(tidyverse)
library(data.table)
library(Matrix)


# Read data ---------------------------------------------------------------------
folder <- "/mnt/nfs_fineprint/tmp/forbio/"
io_codes <- fread(file=paste0(folder,"io_codes.csv"))
fd_codes <- fread(file=paste0(folder,"fd_codes.csv"))
regions <- fread(file=paste0(folder,"regions.csv"))
Y <- readRDS(paste0(folder,"Y.rds"))
E <- readRDS(paste0(folder,"E.rds"))

# settings
country <- "Switzerland"
iso <- regions$iso3c[regions$area==country]
years <- 1997:2017
# yr <- 2017
extensions <- c("roundwood", "secondary")
ext <- extensions[1] # either track flows of roundwood or of secondary wood inputs

# environmental extension
e <- io_codes
e[, roundwood := 1]
e[!com_code %in% c("c01","c02","c03"), roundwood := 0]
e[, secondary := 1]
e[!com_code %in% c("c12","c19"), secondary := 0]


# Run footprint calculations ----------------------------------------------------
for(yr in years){
  L <- readRDS(paste0("/mnt/nfs_fineprint/tmp/forbio/",yr,"_L.rds"))
  Yi <- Y[[as.character(yr)]]
  y <- rowSums(as.matrix(Yi)[, fd_codes$area==country])
  FP <- t(t(as.vector(as.matrix(e[, ..ext]))*L) * y)
  colnames(FP) <- rownames(FP) <- short_index <- paste0(io_codes$iso3c, "_", io_codes$item)
  FP <- as(FP, "TsparseMatrix")
  results <- data.table(origin = rownames(FP)[FP@i + 1], target = colnames(FP)[FP@j + 1], value = FP@x)
  results[,`:=`(iso_origin = str_sub(origin, 1, 3),
                item_origin = str_sub(origin, 5, 100),
                iso_final = str_sub(target, 1, 3),
                item_final = str_sub(target, 5, 100),
                consumer = country,
                year = yr,
                value = value)]
  
  # add auxiliary info on origin and target commodities
  results[,`:=`(continent_origin = io_codes$continent[match(results$iso_origin, io_codes$iso3c)],
                continent_final = io_codes$continent[match(results$iso_final, io_codes$iso3c)])]
  
  # reorder columns
  results <- results %>%
    mutate(value = round(value)) %>% 
    filter(value > 0) %>% 
    select(-origin, -target) %>% 
    relocate(c(consumer, year, continent_origin), .before = iso_origin) %>% 
    relocate(continent_final, .before = iso_final) %>% 
    relocate(value, .after = item_final)
  
  fwrite(results, paste0("output/",iso,"/",iso,"_",ext,"_",yr,".csv"))
  cat(paste0("Calculations done for ", yr, "\n"))
}



# Main results 2015-2017 ----------------------------------------------------
data <- read_csv("output/CHE/CHE_roundwood_2017.csv")
data <- rbind(data, read_csv("output/CHE/CHE_roundwood_2016.csv"))
data <- rbind(data, read_csv("output/CHE/CHE_roundwood_2015.csv"))

# average for 2015-2017, aggregated by continents
results <- data %>% 
  mutate(continent_origin = if_else(iso_origin==iso, iso, continent_origin),
         continent_final = if_else(iso_final==iso, iso, continent_final),) %>% 
  group_by(continent_origin, continent_final, item_final, year) %>% 
  summarise(value = sum(value)) %>% 
  spread(year, value, fill = 0) %>% 
  mutate(value = round((`2015`+`2016`+`2017`)/3,1))


# average for 2015-2017, continents 
results <- data %>% 
  mutate(continent_origin = if_else(iso_origin==iso, iso, continent_origin)) %>% 
  group_by(continent_origin, item_final, year) %>% 
  summarise(value = sum(value)) %>% 
  spread(year, value, fill = 0) %>% 
  mutate(value = round((`2015`+`2016`+`2017`)/3,0)) %>% 
  select(continent_origin,item_final,value) %>% 
  spread(continent_origin, value)

library(ggplot2)
library(tidyr)
library(dplyr)
library(ggalluvial)

# Convert the data to a format suitable for the Sankey diagram
sankey_data <- results %>%
  ungroup() %>%
  mutate(target = item_final) %>%
  select(-item_final) %>%
  gather("source", "value", -target) %>%
  as.data.frame()  # Convert to a plain data frame

# Plot the Sankey-like diagram
ggplot(sankey_data, aes(axis1 = source, axis2 = target, y = value)) +
  geom_alluvium(aes(fill = target)) +
  geom_stratum() +
  geom_text(stat = "stratum", aes(label = after_stat(stratum))) +
  theme_void()



wood_data <- data.table(
  commodity = c("Fibreboard", "Industrial roundwood, coniferous", "Industrial roundwood, non-coniferous",
                "OSB", "Paper and paperboard", "Particle board", "Plywood", "Sawnwood, coniferous",
                "Sawnwood, non-coniferous all", "Veneer sheets", "Wood charcoal", "Wood chips and particles",
                "Wood fuel", "Wood pellets and other agglomerates"),
  category = c("Boards/panels", "Wood", "Wood", "Boards/panels", "Paper", "Boards/panels", 
               "Boards/panels", "Wood", "Wood", "Boards/panels", "Fuel", "Fuel", "Fuel", "Fuel")
)
wood_data$abbreviation <- substr(wood_data$category, 1, 1)

sankey_data <- data %>% 
  group_by(iso_origin, item_final, year) %>% 
  summarise(value = sum(value)) %>% 
  spread(year, value, fill = 0) %>% 
  mutate(value = round((`2015`+`2016`+`2017`)/3,0)) %>% 
  mutate(iso_origin = if_else(iso_origin %in% c("AUT","BRA","CHE","CZE","DEU","FIN","FRA","ROW","RUS","SWE"), iso_origin, "ROW")) %>% 
  ungroup() %>% 
  group_by(iso_origin, item_final) %>% 
  summarise(value = sum(value)) %>% 
  ungroup() %>% 
  select(iso_origin, item_final, value) %>% 
  spread(iso_origin, value) %>%
  filter(item_final != "Dissolving wood pulp") %>% 
  as.data.frame()

sankey_data <- merge(sankey_data, wood_data, by.x = "item_final", by.y = "commodity", all.x = TRUE)

sankey_data <- sankey_data %>% 
  mutate(target = paste(abbreviation, item_final, sep = " - ")) %>% 
  rename(target_label = item_final) %>% 
  gather(source, value, -target, -category, -target_label, -abbreviation) %>% 
  arrange(category)


library(ggplot2)
library(dplyr)
library(ggforce)

# Define color palette
colors <- c("Boards/panels" = "#1f77b4", 
            "Wood" = "#ff7f0e", 
            "Paper" = "#2ca02c", 
            "Fuel" = "#d62728")


ggplot(sankey_data, 
       aes(axis1 = source, axis2 = target, y = value, fill = category)) +
  geom_alluvium() +
  geom_stratum() +
  geom_text(stat = "stratum", aes(label = after_stat(stratum))) +  
  # geom_label(stat = "stratum", aes(label = after_stat(stratum))) +
  scale_x_discrete(limits = c("Source country of roundwood", "Final product"), expand = c(.05, .05)) +
  scale_fill_manual(values = colors) +
  theme(axis.text.y = element_blank(), # Remove y-axis labels
        axis.text.x = element_text(size = 12)) + # Adjust the size as needed
  labs(y = NULL) # Remove y-axis title



library(circlize)

# average for 2015-2017, continents 
circ_data <- data %>% 
  group_by(iso_origin, year) %>% 
  summarise(value = sum(value)) %>% 
  spread(year, value, fill = 0) %>% 
  mutate(value = round((`2015`+`2016`+`2017`)/3,0)) %>% 
  mutate(iso_origin = if_else(value < 100000, "ROW", iso_origin)) %>% 
  ungroup() %>% 
  group_by(iso_origin) %>% 
  summarise(value = sum(value)) %>% 
  select(iso_origin, value) %>% 
  spread(iso_origin, value) %>% 
  ungroup()

circ_matrix <- circ_data %>% 
  as.numeric() %>% 
  diag()

rownames(circ_matrix) <- rep("Switzerland", nrow(circ_matrix))
colnames(circ_matrix) <- colnames(circ_data)

# Create the circular flow diagram
chordDiagram(t(circ_matrix), transparency = 0.5)




