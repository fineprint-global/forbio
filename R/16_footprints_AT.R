library(tidyverse)
library(data.table)
library(Matrix)

agg <- function(x) { 
  x <- as.matrix(x) %*% sapply(unique(colnames(x)),"==",colnames(x))
  return(x) }


# Read data ---------------------------------------------------------------------
io <- fread(file="/mnt/nfs_fineprint/tmp/forbio/io_labels.csv")
su <- fread(file="/mnt/nfs_fineprint/tmp/forbio/su_labels.csv")
fd <- fread(file="/mnt/nfs_fineprint/tmp/forbio/fd_labels.csv")
regions <- fread(file="/mnt/nfs_fineprint/tmp/forbio/regions.csv")
Z <- readRDS("/mnt/nfs_fineprint/tmp/forbio/Z.rds")
Y <- readRDS("/mnt/nfs_fineprint/tmp/forbio/Y.rds")
X <- readRDS("/mnt/nfs_fineprint/tmp/forbio/X.rds")
# E <- readRDS("/mnt/nfs_fineprint/tmp/forbio/E.rds")
# environmental extension
e <- io
e[, roundwood := 1]
e[!com_code %in% c("c01","c02","c03"), roundwood := 0]
e[, secondary := 1]
e[!com_code %in% c("c12","c19"), secondary := 0]
items <- fread("inst/items.csv")[1:23]


# Set parameter ---------------------------------------------------------------------
# define country
area <- "Austria"
iso <- regions$iso3c[regions$area==area]
code <- regions$area_code[regions$area==area]

# define extension
extensions <- c("roundwood", "secondary")
ext <- extensions[1]

# define year
years <- 2015:2023
yr <- 2020



# various analyses ---------------------------------------------------------------------
# sup_c <- readRDS("/mnt/nfs_fineprint/tmp/forbio/mr_sup_c.rds")
# sup <- readRDS("/mnt/nfs_fineprint/tmp/forbio/mr_sup.rds")
# use <- readRDS("data/use_final.rds")
# fbs <- readRDS("data/fbs_final.rds")

# sup_c <- sup_c[[as.character(yr)]]
# sup <- sup[[as.character(yr)]]
# use <- use[year==yr & area=="Austria", ]
# fbs <- fbs[year %in% 2015:2017 & area=="Austria",]
# write_csv(fbs,"output/AUT/fbs.csv")
# 
# mr_use <- readRDS("/mnt/nfs_fineprint/tmp/forbio/mr_use.rds")
# mr_use <- mr_use[[as.character(yr)]]
# at_use <- as.matrix(mr_use[, su$iso3c==iso])
# at_use_detailed <- cbind(io, use = rowSums(at_use) + rowSums(Y[[as.character(yr)]][, fd$area==area]))
# # fwrite(at_use_detailed, "output/AUT/use_per_origin.csv")
# rownames(at_use) <- paste0(io$com_code, "_", io$item)
# at_use <- t(agg(t(at_use)))
# write.csv(at_use, "output/AUT/use.csv")
# 
# mr_sup <- readRDS("/mnt/nfs_fineprint/tmp/forbio/mr_sup.rds")
# mr_sup <- mr_sup[[as.character(yr)]]
# at_sup <- as.matrix(mr_sup[su$iso3c==iso,])
# colnames(at_sup) <- paste0(io$com_code, "_", io$item)
# at_sup <- agg(at_sup)
# rownames(at_sup) <- colnames(at_use)
# write.csv(at_sup, "output/AUT/supply.csv")
# at_exports <- btd[year==yr & from==area]
# fwrite(at_exports, "output/AUT/exports.csv")




# # comparison of trade data ---------------------------------------------------------------------
# btd_final <- readRDS("data/btd_final.rds")
# btd_final[, `:=`(item = io[1:23, item][match(btd_final$com_code, io[1:23, com_code])],
#                  from = regions$area[match(btd_final$from_code, regions$area_code)],
#                  to = regions$area[match(btd_final$to_code, regions$area_code)])]
# btd_bal <- readRDS("data/btd_bal.rds")
# btd_bal[, `:=`(from = regions$area[match(btd_bal$from_code, regions$area_code)],
#                to = regions$area[match(btd_bal$to_code, regions$area_code)],
#                item = items$item[match(btd_bal$com_code, items$com_code)])]
# btd <- readRDS("data/btd.rds")
# mr_use <- readRDS("/mnt/nfs_fineprint/tmp/forbio/mr_use.rds")
# 
# 
# # comparison of import data ---------------------------------------------------------------------
# results <- data.table()
# for(yr in years){
#   at_btd <- btd[year==yr & to==area & round(value_fao) != 0]
#   at_btd_final <- btd_final[year==yr & from!=area & to==area & round(value) != 0]
#   at_use <- as.matrix(mr_use[[as.character(yr)]][, su$iso3c==iso])
#   at_y <- Y[[as.character(yr)]][, fd$area==area]
#   at_use <- cbind(io, use = rowSums(at_use) + rowSums(at_y))
#   
#   results <- rbindlist(list(results, 
#                             at_btd[,.(from_code,from,com_code,item,year,source="FAO_btd",value=round(value_fao))],
#                             at_btd_final[,.(from_code,from,com_code,item,year,source="FORBIO_btd",value=round(value))],
#                             at_use[round(use) != 0 & area != "Austria",
#                                    .(from_code=area_code,from=area,com_code,item,year=yr,source="FORBIO_use",value=round(use))]))
# }
# 
# # calculate average and write results
# results <- results %>% 
#   spread(year, value, fill = 0)
# setDT(results)
# results[, value := round(rowMeans(.SD),2), .SDcols = c("2015", "2016", "2017")]
# fwrite(results, paste0("output/",iso,"/imports_all_years.csv"))
# 
# results <- results %>% 
#   select(-"2015", -"2016", -"2017") %>% 
#   spread(source, value, fill = 0)
# fwrite(results, paste0("output/",iso,"/imports.csv"))
# 
# 
# 
# # comparison of export data ---------------------------------------------------------------------
# results <- data.table()
# for(yr in years){
#   at_btd <- btd[year==yr & from==area & round(value_max) != 0]
#   at_btd_final <- btd_final[year==yr & from==area & to!=area & round(value) != 0]
#   at_btd_bal <- btd_bal[year==yr & from==area & to!=area & round(value) != 0]
#   
#   at_exp <- as.matrix(mr_use[[as.character(yr)]][io$iso3c==iso, su$iso3c!=iso])
#   rownames(at_exp) <- io$com_code[io$iso3c==iso]
#   colnames(at_exp) <- su$iso3c[su$iso3c!=iso]
#   at_exp <- agg(t(agg(at_exp)))
#   at_exp <- data.table(iso3c = rownames(at_exp), at_exp)
#   at_exp <- gather(at_exp, com_code, value, -iso3c)
#   at_y <- Y[[as.character(yr)]][io$iso3c==iso, fd$area!=area]
#   rownames(at_y) <- io$com_code[io$iso3c==iso]
#   colnames(at_y) <- fd$iso3c[fd$iso3c!=iso]
#   at_y <- agg(t(agg(at_y)))
#   at_y <- data.table(iso3c = rownames(at_y), at_y)
#   at_y <- gather(at_y, com_code, value, -iso3c)
#   at_exp <- merge(io, at_exp, all = TRUE)
#   at_exp <- merge(at_exp, at_y, all = TRUE)
#   at_exp[, `:=`(value.x = ifelse(is.na(value.x), 0, value.x),
#                 value.y = ifelse(is.na(value.y), 0, value.y))]
#   at_exp[, value := value.x + value.y]
#   
#   results <- rbindlist(list(results, 
#                             at_btd[,.(to_code,to,com_code,item,year,source="FAO_btd",value=round(value_fao))],
#                             at_btd[,.(to_code,to,com_code,item,year,source="BACI_btd",value=round(value_baci))],
#                             at_btd_final[,.(to_code,to,com_code,item,year,source="FORBIO_btd",value=round(value))],
#                             at_btd_bal[,.(to_code,to,com_code,item,year,source="btd_bal",value=round(value))],
#                             at_exp[round(value) != 0, .(to_code=area_code,to=area,com_code,item,year=yr,source="FORBIO_use",value=round(value))]))
# }
# 
# # calculate average and write results
# results_yr <- results %>% 
#   spread(year, value, fill = 0)
# setDT(results_yr)
# fwrite(results_yr, paste0("output/",iso,"/exports_all_years.csv"))
# 
# results_23 <- results %>% 
#   filter(year==2023) %>% 
#   spread(source, value, fill = 0)
# fwrite(results_23, paste0("output/",iso,"/exports_2023.csv"))
# 
# results_20 <- results %>% 
#   filter(year==2020) %>% 
#   spread(source, value, fill = 0)


# define RM function --------------------------------------------------------------
RM <- function(L_inverse=L, extension, data_vector, indicator) {
  FP <- t(t(extension*L_inverse) * data_vector)
  colnames(FP) <- rownames(FP) <- short_index <- paste0(io$iso3c, "_", io$item)
  FP <- as(FP, "TsparseMatrix")
  results <- data.table(origin = rownames(FP)[FP@i + 1], target = colnames(FP)[FP@j + 1], value = FP@x)
  results[,`:=`(iso_origin = str_sub(origin, 1, 3),
                item_origin = str_sub(origin, 5, 100),
                iso_final = str_sub(target, 1, 3),
                item_final = str_sub(target, 5, 100),
                country = area,
                year = yr,
                extension = ext,
                indicator = indicator,
                value = value)]
  
  # add auxiliary info on origin and target commodities
  results[,`:=`(continent_origin = io$continent[match(results$iso_origin, io$iso3c)],
                continent_final = io$continent[match(results$iso_final, io$iso3c)])]
  
  # reorder columns
  results <- results %>%
    mutate(value = round(value)) %>% 
    filter(value > 0) %>% 
    select(-origin, -target) %>% 
    relocate(c(country, year, continent_origin), .before = iso_origin) %>% 
    relocate(continent_final, .before = iso_final) %>% 
    relocate(value, .after = item_final)
  
  results
}

# results <- data.table()
# imports <- data.table()
# exports <- data.table()
# 
# for(yr in years){
#   
#   L <- readRDS(paste0("/mnt/nfs_fineprint/tmp/forbio/L_",yr,".rds"))
#   Xi <- X[, as.character(yr)]
#   Yi <- Y[[as.character(yr)]]
#   Zi <- Z[[as.character(yr)]]
#   
#   # calculate RMX/RMM --------------------------------------------------------------
#   exports <- cbind(Zi, Yi)
#   exports[io$area!=area,] <- 0
#   exports <- rowSums(exports[, c(io$area!=area, fd$area!=area)])
#   imports <- cbind(Zi, Yi)
#   imports[io$area==area,] <- 0
#   imports <- rowSums(imports[, c(io$area==area, fd$area==area)])
#   
#   final_demand <- rowSums(Yi[, fd$area==area])
#   # input <- rowSums(Zi[,io$area==area]) + rowSums(Yi[, fd$area==area])
#   
#   for(ext in extensions){
#     RMX <- RM(extension = as.vector(as.matrix(e[, ..ext])), data_vector = exports, indicator = "RMX")
#     RMM <- RM(extension = as.vector(as.matrix(e[, ..ext])), data_vector = imports, indicator = "RMM")
#     RMC <- RM(extension = as.vector(as.matrix(e[, ..ext])), data_vector = final_demand, indicator = "RMC")
#     RMI <- rbind(RMC, RMX) %>% 
#       group_by(country, year, continent_origin, iso_origin, item_origin, continent_final, iso_final, item_final) %>% 
#       summarise(value = sum(value, na.rm = TRUE)) %>% 
#       mutate(extension = ext, indicator = "RMI")
#     results <- rbindlist(list(results,RMX,RMM,RMC,RMI))
#   }
#   
#   cat(paste0("Calculations done for ", yr, "\n"))
#   
# }
# 
# # calculate average and write results
# results <- results %>% 
#   spread(year, value)
# setDT(results)
# results[, c("2015", "2016", "2017") := lapply(.SD, function(x) replace(x, is.na(x), 0)), .SDcols = c("2015", "2016", "2017")]
# results[, value := rowMeans(.SD), .SDcols = c("2015", "2016", "2017")]
# fwrite(results, paste0("output/",iso,"/results.csv"))




# plot the results ------------------------
library(networkD3)
area <- "Austria"
yr <- 2022

L <- readRDS(paste0("/mnt/nfs_fineprint/tmp/forbio/L_",yr,".rds"))
Xi <- X[, as.character(yr)]
Yi <- Y[[as.character(yr)]]
Zi <- Z[[as.character(yr)]]

final_demand <- rowSums(Yi[, fd$area==area])

results <- data.table()

for(ext in extensions){
  RMC <- RM(extension = as.vector(as.matrix(e[, ..ext])), data_vector = final_demand, indicator = "RMC")
  results <- rbindlist(list(results,RMC))
}

results[iso_origin==iso, continent_origin := country]
results[iso_final==iso, continent_final := country]


# Create the Links data frame
links1 <- results[, .(value = sum(value)), by = .(item_origin, continent_origin)]
links2 <- results[, .(value = sum(value)), by = .(continent_origin, continent_final)]
links3 <- results[, .(value = sum(value)), by = .(continent_final, item_final)]
links4 <- results[, .(value = sum(value)), by = .(item_final)]
links4[, consumer := area]

links1[, item_origin := paste0(item_origin, " ")]
links1[, continent_origin := paste0(continent_origin, " ")]
links2[, continent_origin := paste0(continent_origin, " ")]
links4[, consumer := paste0(consumer, "  ")]
# links2[, continent_final := paste0(continent_final, "")]
# links3[, continent_final := paste0(continent_final, "")]
# links3[, item_final := paste0(item_final, "")]

# Combine all unique node names
all_nodes <- unique(c(links1$item_origin, links1$continent_origin, 
                      links2$continent_origin, links2$continent_final,
                      links3$continent_final, links3$item_final,
                      links4$item_final, links4$consumer))
nodes <- data.frame(name = all_nodes)

# Create the Links data frame
links <- links1[, .(source = match(item_origin, all_nodes) - 1,
                    target = match(continent_origin, all_nodes) - 1,
                    value = value)]
links <- rbind(links, links2[, .(source = match(continent_origin, all_nodes) - 1,
                                 target = match(continent_final, all_nodes) - 1,
                                 value = value)])
links <- rbind(links, links3[, .(source = match(continent_final, all_nodes) - 1,
                                 target = match(item_final, all_nodes) - 1,
                                 value = value)])
links <- rbind(links, links4[, .(source = match(item_final, all_nodes) - 1,
                                 target = match(consumer, all_nodes) - 1,
                                 value = value)])

# Define colors
unique_nodes <- length(unique(trimws(nodes$name)))
# colors <- viridis::viridis(unique_nodes)
# colors <- RColorBrewer::brewer.pal(unique_nodes, "Set3")
# colors <- colorRampPalette(c("darkorange","darkviolet","orangered","gold","limegreen","olivedrab","yellowgreen","magenta","mediumslateblue","blue","deepskyblue","slategray","turquoise","khaki","royalblue","firebrick","sandybrown","orchid","violet","black","yellow","deeppink","dodgerblue","whitesmoke","darkgreen","darkblue","purple","brown","peru","gray","rosybrown","thistle"))(unique_nodes)
colors <- c("darkorange","gold","darkviolet","mediumslateblue","limegreen","orangered","slategray","magenta","yellowgreen","blue","olivedrab","deepskyblue","turquoise","khaki","royalblue","firebrick","sandybrown","orchid","violet","yellow","whitesmoke","black","deeppink","dodgerblue","darkgreen","darkblue","purple","brown","peru","gray","rosybrown","thistle")[1:unique_nodes]

node_colors <- setNames(colors, unique(trimws(nodes$name)))
nodes$color <- node_colors[trimws(nodes$name)]
# Ensure links have the same colors
links$color <- node_colors[trimws(nodes$name)[links$source + 1]] # +1 because R is 1-indexed

# Create the Sankey diagram with node colors
sankey <- sankeyNetwork(Links = links, Nodes = nodes,
                        Source = "source", Target = "target",
                        Value = "value", NodeID = "name",
                        fontSize = 34, nodeWidth = 100, fontFamily = "Calibri",
                        LinkGroup = "color", NodeGroup = "color", iterations = 0, 
                        colourScale = JS(sprintf("d3.scaleOrdinal().domain(%s).range(%s)",
                                                 jsonlite::toJSON(unique(gsub(" ", "", nodes$name))),
                                                 jsonlite::toJSON(colors))))

htmlwidgets::onRender(
  sankey,
  '
  function(el, x) {
    d3.selectAll(".node text").attr("text-anchor", "begin").attr("x", 20);
  }
  '
)

# javascript_string <- 
#   'function(el, x){
#     d3.select(el).selectAll(".node text")
#       .text(d => d.name + " (" + d.value + " Mm3" + ")");
#   }'
# 
# htmlwidgets::onRender(x = p, jsCode = javascript_string)



# global footprint
final_demand_material <- rowSums(Yi[, fd$fd=="material use"])
final_demand_energy <- rowSums(Yi[, fd$fd=="energy use"])

results_material <- data.table()
results_energy <- data.table()
for(ext in extensions){
  RMC <- RM(extension = as.vector(as.matrix(e[, ..ext])), data_vector = final_demand_material, indicator = "RMC")
  results_material <- rbindlist(list(results_material,RMC))
  RMC <- RM(extension = as.vector(as.matrix(e[, ..ext])), data_vector = final_demand_energy, indicator = "RMC")
  results_energy <- rbindlist(list(results_energy,RMC))
}

cat("roundwood - material:", sum(results_material[extension=="roundwood", value]))
cat("roundwood - energy:", sum(results_energy[extension=="roundwood", value]))
cat("secondary - material:", sum(results_material[extension=="secondary", value]))
cat("secondary - energy:", sum(results_energy[extension=="secondary", value]))
