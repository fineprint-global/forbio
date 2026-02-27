library(tidyverse)
library(data.table)
library(Matrix)


# Read data ---------------------------------------------------------------------
folder_forbio <- "/mnt/nfs_fineprint/tmp/forbio/"
io_labels <- fread(file=paste0(folder_forbio,"io_labels.csv"))
fd_labels <- fread(file=paste0(folder_forbio,"fd_labels.csv"))
regions <- fread(file=paste0(folder_forbio,"regions.csv"))
items <- fread(file=paste0(folder_forbio,"items.csv"))
folder_rex <- "/mnt/nfs_fineprint/tmp/rex/"
regions_rex <- read_csv(file=paste0(folder_rex,"rex3_regions.csv"))
io_labels_rex <- read_csv(file=paste0(folder_rex,"rex3_io_labels.csv"), col_names = FALSE)
names(io_labels_rex) <- c("area", "product")
cf_biodiv <- fread("inst/biodiv_cf.csv")

# set year
yr <- 2022

# Load IO data ------------------
L_forbio <- readRDS(paste0(folder_forbio,"/L_", yr, ".rds"))
L_rex <- readRDS(paste0(folder_rex, "REX3_", yr, "/L.rds"))
Z_rex <- readRDS(paste0(folder_rex, "REX3_", yr, "/Z.rds"))
Y_rex <- readRDS(paste0(folder_rex, "REX3_", yr, "/Y.rds"))
Z_b <- readRDS(paste0(folder_forbio,"/forbio-rex/Z_b_", yr, ".rds"))


# Derive A_b ------------------
A_b <- t(t(Z_b) / (rowSums(Z_rex) + rowSums(Y_rex)))
A_b[!is.finite(A_b)] <- 0
A_b[A_b < 0] <- 0


# settings ------------------
# country <- "Austria"
country <- "Switzerland"
iso <- regions$iso3c[regions$area==country]
country_code <- regions$area_code[regions$area==country]
extensions <- c("roundwood", "secondary")
ext <- extensions[1] # either track flows of roundwood or of secondary wood inputs

# environmental extension
e <- io_labels
e[, roundwood := 1]
e[!com_code %in% c("c01","c02","c03"), roundwood := 0]
e[, secondary := 1]
e[!com_code %in% c("c12","c19"), secondary := 0]
e[, cf := cf_biodiv$cf[match(e$iso3c, cf_biodiv$iso3c)]]
e[is.na(cf) | roundwood != 1, cf := 0]

wood_data <- data.table(
  commodity = c("Fibreboard", "Industrial roundwood, coniferous", "Industrial roundwood, non-coniferous",
                "OSB", "Paper and paperboard", "Particle board", "Plywood", "Sawnwood, coniferous",
                "Sawnwood, non-coniferous all", "Veneer sheets", "Wood charcoal", "Wood chips and particles",
                "Wood fuel", "Wood pellets and other agglomerates"),
  category = c("Boards & panels", "Roundwood", "Roundwood", "Boards & panels", "Paper", "Boards & panels", 
               "Boards & panels", "Sawnwood", "Sawnwood", "Boards & panels", "Wood fuels", "Wood fuels", "Wood fuels", "Wood fuels")
)



# Define final demand vector (= total output of Swiss construction sector) ------------------
y_rex <- rowSums(Y_rex) + rowSums(Z_rex)
y_rex[io_labels_rex$area != country] <- 0
y_rex[io_labels_rex$product != "Construction (45)"] <- 0


# Supply chain calculations ------------------
part2 <- A_b %*% t(t(L_rex) * y_rex)
saveRDS(part2, paste0("output/",iso,"/",iso,"_",yr,"_construction_part2.rds"))
part1a <- t(t(e[, roundwood] * L_forbio) * rowSums(part2))
part1b <- t(t(e[, secondary] * L_forbio) * rowSums(part2))
part1c <- t(t(e[, cf] * L_forbio) * rowSums(part2))



# restructure and save part1a -------
colnames(part1a) <- rownames(part1a) <- short_index <- paste0(io_labels$iso3c, "_", io_labels$item)
part1a <- as(part1a, "TsparseMatrix")
results1a <- data.table(origin = rownames(part1a)[part1a@i + 1], target = colnames(part1a)[part1a@j + 1], value = part1a@x)
results1a[,`:=`(iso_origin = str_sub(origin, 1, 3),
                item_origin = str_sub(origin, 5, 100),
                iso_final = str_sub(target, 1, 3),
                item_final = str_sub(target, 5, 100),
                consumer = country,
                year = yr,
                value = value)]

# add auxiliary info on origin and target commodities
results1a[,`:=`(continent_origin = io_labels$continent[match(results1a$iso_origin, io_labels$iso3c)],
                continent_final = io_labels$continent[match(results1a$iso_final, io_labels$iso3c)])]

# reorder columns
results1a <- results1a %>%
  mutate(value = round(value)) %>% 
  filter(value > 0) %>% 
  select(-origin, -target) %>% 
  relocate(c(consumer, year, continent_origin), .before = iso_origin) %>% 
  relocate(continent_final, .before = iso_final) %>% 
  relocate(value, .after = item_final)

fwrite(results1a, paste0("output/",iso,"/",iso,"_",yr,"_construction_part1_roundwood.csv"))



# restructure and save part1b -------
colnames(part1b) <- rownames(part1b) <- short_index <- paste0(io_labels$iso3c, "_", io_labels$item)
part1b <- as(part1b, "TsparseMatrix")
results1b <- data.table(origin = rownames(part1b)[part1b@i + 1], target = colnames(part1b)[part1b@j + 1], value = part1b@x)
results1b[,`:=`(iso_origin = str_sub(origin, 1, 3),
                item_origin = str_sub(origin, 5, 100),
                iso_final = str_sub(target, 1, 3),
                item_final = str_sub(target, 5, 100),
                consumer = country,
                year = yr,
                value = value)]

# add auxiliary info on origin and target commodities
results1b[,`:=`(continent_origin = io_labels$continent[match(results1b$iso_origin, io_labels$iso3c)],
                continent_final = io_labels$continent[match(results1b$iso_final, io_labels$iso3c)])]

# reorder columns
results1b <- results1b %>%
  mutate(value = round(value)) %>% 
  filter(value > 0) %>% 
  select(-origin, -target) %>% 
  relocate(c(consumer, year, continent_origin), .before = iso_origin) %>% 
  relocate(continent_final, .before = iso_final) %>% 
  relocate(value, .after = item_final)

fwrite(results1b, paste0("output/",iso,"/",iso,"_",yr,"_construction_part1_secondary.csv"))



# restructure and save part1c -------
colnames(part1c) <- rownames(part1c) <- short_index <- paste0(io_labels$iso3c, "_", io_labels$item)
part1c <- as(part1c, "TsparseMatrix")
results1c <- data.table(origin = rownames(part1c)[part1c@i + 1], target = colnames(part1c)[part1c@j + 1], value = part1c@x)
results1c[,`:=`(iso_origin = str_sub(origin, 1, 3),
                item_origin = str_sub(origin, 5, 100),
                iso_final = str_sub(target, 1, 3),
                item_final = str_sub(target, 5, 100),
                consumer = country,
                year = yr,
                value = value)]

# add auxiliary info on origin and target commodities
results1c[,`:=`(continent_origin = io_labels$continent[match(results1c$iso_origin, io_labels$iso3c)],
                continent_final = io_labels$continent[match(results1c$iso_final, io_labels$iso3c)])]

# reorder columns
results1c <- results1c %>%
  filter(value > 0) %>% 
  select(-origin, -target) %>% 
  relocate(c(consumer, year, continent_origin), .before = iso_origin) %>% 
  relocate(continent_final, .before = iso_final) %>% 
  relocate(value, .after = item_final)

fwrite(results1c, paste0("output/",iso,"/",iso,"_",yr,"_construction_part1_biodiversity.csv"))



# restructure and save part2 -------
part2 <- readRDS(paste0("output/",iso,"/",iso,"_",yr,"_construction_part2.rds"))
colnames(part2) <- paste0(io_labels_rex$area, "_", io_labels_rex$product)
rownames(part2) <- paste0(io_labels$iso3c, "_", io_labels$item)
part2 <- as(part2, "TsparseMatrix")
results2 <- data.table(origin = rownames(part2)[part2@i + 1], target = colnames(part2)[part2@j + 1], value = part2@x)
results2[, value := round(value)]
results2 <- results2[value > 0]
results2[, c("iso_origin", "item_origin") := tstrsplit(origin, "_", fixed=TRUE)]
results2[, c("country_final", "item_final") := tstrsplit(target, "_", fixed=TRUE)]
results2[,`:=`(consumer = country, year = yr, value = value,
               origin = NULL, target = NULL)]

# add auxiliary info on origin and target commodities
results2[,`:=`(continent_origin = io_labels$continent[match(results2$iso_origin, io_labels$iso3c)],
               country_origin = io_labels$area[match(results2$iso_origin, io_labels$iso3c)],
               iso_final = regions_rex$iso3c[match(results2$country_final, regions_rex$country)])]
results2[,`:=`(continent_final = regions_rex$continent[match(results2$iso_final, regions_rex$iso3c)])]
results2[,`:=`(item_group_origin = wood_data$category[match(results2$item_origin, wood_data$commodity)])]

# reorder columns
results2 <- results2 %>%
  relocate(c(consumer, year, continent_origin), .before = iso_origin) %>% 
  relocate(c(country_origin, continent_final, iso_final, country_final), .after = iso_origin) %>% 
  relocate(value, .after = item_final)

fwrite(results2, paste0("output/",iso,"/",iso,"_",yr,"_construction_part2.csv"))








# library(ggplot2)
# library(tidyr)
# library(dplyr)
# library(ggalluvial)
library(networkD3)

# read data
results1a <- fread(paste0("output/",iso,"/",iso,"_",yr,"_construction_part1_roundwood.csv"))
results1b <- fread(paste0("output/",iso,"/",iso,"_",yr,"_construction_part1_secondary.csv"))
results1c <- fread(paste0("output/",iso,"/",iso,"_",yr,"_construction_part1_biodiversity.csv"))
# results1 <- as.data.table(rbind(results1a, results1b))
results1 <- results1c
results1[iso_origin==iso, continent_origin := country]
results1[iso_final==iso, continent_final := country]
# results1[, value := round(value/1000)]
# results1 <- results1[value != 0, ]

# Create the Links data frame
links1 <- results1[, .(value = sum(value)), by = .(item_origin, continent_origin)]
links2 <- results1[, .(value = sum(value)), by = .(continent_origin, continent_final)]
links3 <- results1[, .(value = sum(value)), by = .(continent_final, item_final)]
links4 <- results1[, .(value = sum(value)), by = .(item_final)]
links4[, consumer := "Construction"]

links1[, item_origin := paste0(item_origin, " ")]
links1[, continent_origin := paste0(continent_origin, " ")]
links2[, continent_origin := paste0(continent_origin, " ")]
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
colors <- c("darkorange","gold","darkviolet","mediumslateblue","yellowgreen","limegreen","orangered","magenta","blue","olivedrab","slategray","deepskyblue","turquoise","khaki","royalblue","firebrick","sandybrown","orchid","violet","yellow","whitesmoke","black","deeppink","dodgerblue","darkgreen","darkblue","purple","brown","peru","gray","rosybrown","thistle")[1:unique_nodes]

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




