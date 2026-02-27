library(tidyverse)
library(data.table)
library(Matrix)


# Read data ---------------------------------------------------------------------
folder_forbio <- "/mnt/nfs_fineprint/tmp/forbio/"
io_labels <- fread(file=paste0(folder_forbio,"io_labels.csv"))
fd_labels <- fread(file=paste0(folder_forbio,"fd_labels.csv"))
# fd_labels <- unique(fd_labels[, .(area_code, iso3c, area, continent)])
regions <- fread(file=paste0(folder_forbio,"regions.csv"))
items <- fread(file=paste0(folder_forbio,"items.csv"))
folder_rex <- "/mnt/nfs_fineprint/tmp/rex/"
regions_rex <- read_csv(file=paste0(folder_rex,"rex3_regions.csv"))
io_labels_rex <- read_csv(file=paste0(folder_rex,"rex3_io_labels.csv"), col_names = FALSE)
names(io_labels_rex) <- c("area", "product")
cf <- fread("inst/biodiv_cf.csv")


# settings
yr <- 2020
country <- "Austria"
iso <- regions$iso3c[regions$area==country]
country_code <- regions$area_code[regions$area==country]
extensions <- c("roundwood", "secondary")
ext <- extensions[1] # either track flows of roundwood or of secondary wood inputs


# Load IO data ------------------
L_forbio <- readRDS(paste0(folder_forbio,"/L_", yr, ".rds"))
L_rex <- readRDS(paste0(folder_rex, "REX3_", yr, "/L.rds"))
Z_rex <- readRDS(paste0(folder_rex, "REX3_", yr, "/Z.rds"))
Y_rex <- readRDS(paste0(folder_rex, "REX3_", yr, "/Y.rds"))
y_rex <- as.matrix(Y_rex)[, regions_rex$country==country]
Z_b <- readRDS(paste0(folder_forbio,"/forbio-rex/Z_b_", yr, ".rds"))
Y_forbio <- readRDS(paste0(folder_forbio,"/Y.rds"))
y_forbio <- Y_forbio[[as.character(yr)]]


# Derive A_b ------------------
A_b <- t(t(Z_b) / (rowSums(Z_rex) + rowSums(Y_rex)))
A_b[!is.finite(A_b)] <- 0
A_b[A_b < 0] <- 0


# environmental extension
e <- io_labels
e[, roundwood := 1]
e[!com_code %in% c("c01","c02","c03"), roundwood := 0]
e[, secondary := 1]
e[!com_code %in% c("c12","c19"), secondary := 0]
e[, cf := cf$cf[match(e$iso3c, cf$iso3c)]]
e[is.na(cf) | roundwood != 1, cf := 0]



# Footprint calculations

# Supply chain calculations ------------------
part3 <- t(t(L_rex) * y_rex)
part2 <- A_b %*% part3
part1 <- t(t(e[, roundwood] * L_forbio) * rowSums(part2))
part1e <- as(t(t(e[, roundwood] * L_forbio) * y_forbio[, fd_labels$iso3c==iso & fd_labels$fd=="energy use"]), "TsparseMatrix")
# part1_secondary <- t(t(e[, secondary] * L_forbio) * rowSums(part2))
# part1_biodiv <- t(t(e[, cf] * L_forbio) * rowSums(part2))

# check
data <- data.table(io_labels, part2 = round(rowSums(part2)), L = round(colSums(e[, roundwood] * L_forbio), 2))
data %>% group_by(item) %>% summarise(max= max(L), min = min(L), mean = round(mean(L),2), median = median(L)) %>% View()


# restructure and save part1 -------
colnames(part1e) <- rownames(part1e) <- short_index <- paste0(io_labels$iso3c, "_", io_labels$item)
results_e <- data.table(origin = rownames(part1e)[part1e@i + 1], 
                        target = colnames(part1e)[part1e@j + 1], 
                        value = part1e@x)
results_e[,`:=`(iso_origin = str_sub(origin, 1, 3),
                item_origin = str_sub(origin, 5, 100),
                iso_intermed = str_sub(target, 1, 3),
                item_intermed = str_sub(target, 5, 100),
                consumer = country,
                year = yr,
                value = value)]

# add auxiliary info on origin and target commodities
results_e[,`:=`(continent_origin = io_labels$continent[match(results_e$iso_origin, io_labels$iso3c)],
                continent_intermed = io_labels$continent[match(results_e$iso_intermed, io_labels$iso3c)])]
results_e[,`:=`(item_group_intermed = items$item_group[match(results_e$item_intermed, items$item)])]

# reorder columns
results_e <- results_e %>%
  mutate(value = round(value)) %>% 
  filter(value > 0) %>% 
  select(-origin, -target) %>% 
  relocate(c(consumer, year, continent_origin), .before = iso_origin) %>% 
  relocate(continent_intermed, .before = iso_intermed) %>% 
  relocate(value, .after = item_group_intermed)

fwrite(results_e, paste0("output/",iso,"/",iso,"_",yr,"_part1e_roundwood.csv"))



colnames(part1) <- rownames(part1) <- short_index <- paste0(io_labels$iso3c, "_", io_labels$item)
part1 <- as(part1, "TsparseMatrix")
results1 <- data.table(origin = rownames(part1)[part1@i + 1], 
                       target = colnames(part1)[part1@j + 1], 
                       value = part1@x)
results1[,`:=`(iso_origin = str_sub(origin, 1, 3),
                item_origin = str_sub(origin, 5, 100),
                iso_intermed = str_sub(target, 1, 3),
                item_intermed = str_sub(target, 5, 100),
                consumer = country,
                year = yr,
                value = value)]

# add auxiliary info on origin and target commodities
results1[,`:=`(continent_origin = io_labels$continent[match(results1$iso_origin, io_labels$iso3c)],
                continent_intermed = io_labels$continent[match(results1$iso_intermed, io_labels$iso3c)])]
results1[,`:=`(item_group_intermed = items$item_group[match(results1$item_intermed, items$item)])]

# reorder columns
results1 <- results1 %>%
  mutate(value = round(value)) %>% 
  filter(value > 0) %>% 
  select(-origin, -target) %>% 
  relocate(c(consumer, year, continent_origin), .before = iso_origin) %>% 
  relocate(continent_intermed, .before = iso_intermed) %>% 
  relocate(value, .after = item_group_intermed)

fwrite(results1, paste0("output/",iso,"/",iso,"_",yr,"_part1_roundwood.csv"))


# restructure and save part2 -------
rex_ind <- fread("inst/forbio-rex/rex_industries.csv")
rex_prod <- read.csv("inst/forbio-rex/rex_products.csv")
rex_ind$industry <- rex_prod$items
colnames(part2) <- paste0(io_labels_rex$area, "_", io_labels_rex$product)
rownames(part2) <- paste0(io_labels$iso3c, "_", io_labels$item)
part2 <- as(part2, "TsparseMatrix")
results2 <- data.table(intermed = rownames(part2)[part2@i + 1], target = colnames(part2)[part2@j + 1], value = part2@x)
results2[, value := round(value)]
results2 <- results2[value > 0]
results2[, c("iso_intermed", "item_intermed") := tstrsplit(intermed, "_", fixed=TRUE)]
results2[, c("country_final", "item_final") := tstrsplit(target, "_", fixed=TRUE)]
results2[,`:=`(consumer = country, year = yr, value = value,
               intermed = NULL, target = NULL)]

# add auxiliary info on intermed and target commodities
results2[,`:=`(continent_intermed = io_labels$continent[match(results2$iso_intermed, io_labels$iso3c)],
               country_intermed = io_labels$area[match(results2$iso_intermed, io_labels$iso3c)],
               iso_final = regions_rex$iso3c[match(results2$country_final, regions_rex$country)])]
results2[,`:=`(continent_final = regions_rex$continent[match(results2$iso_final, regions_rex$iso3c)])]
results2[,`:=`(item_group_intermed = items$item_group[match(results2$item_intermed, items$item)])]
results2[,`:=`(item_group_final = rex_ind$group[match(results2$item_final, rex_ind$industry)])]

# reorder columns
results2 <- results2 %>%
  relocate(c(consumer, year, continent_intermed), .before = iso_intermed) %>% 
  relocate(c(country_intermed, continent_final, iso_final, country_final), .after = iso_intermed) %>% 
  relocate(value, .after = item_final)

fwrite(results2, paste0("output/",iso,"/",iso,"_",yr,"_part2.csv"))








# library(ggplot2)
# library(tidyr)
# library(dplyr)
# library(ggalluvial)
library(networkD3)

# read data
# results1a <- fread(paste0("output/",iso,"/",iso,"_",yr,"_construction_part1_roundwood.csv"))
# results1b <- fread(paste0("output/",iso,"/",iso,"_",yr,"_construction_part1_secondary.csv"))
# results1c <- fread(paste0("output/",iso,"/",iso,"_",yr,"_construction_part1_biodiversity.csv"))
# results1 <- as.data.table(rbind(results1a, results1b))
# results1 <- results1c
results1[iso_origin==iso, continent_origin := country]
results1[iso_intermed==iso, continent_intermed := country]
# results1[, value := round(value/1000)]
# results1 <- results1[value != 0, ]

# Create the Links data frame
links1 <- results1[, .(value = sum(value)), by = .(item_origin, continent_origin)]
links2 <- results1[, .(value = sum(value)), by = .(continent_origin, continent_intermed)]
links3 <- results1[, .(value = sum(value)), by = .(continent_intermed, item_group_intermed)]
links4 <- results2[, .(value = sum(value)), by = .(item_group_intermed,item_group_final)]
# links4[, consumer := "Construction"]

links1[, item_origin := paste0(item_origin, " ")]
links1[, continent_origin := paste0(continent_origin, " ")]
links2[, continent_origin := paste0(continent_origin, " ")]
# links2[, continent_final := paste0(continent_final, "")]
# links3[, continent_final := paste0(continent_final, "")]
# links3[, item_final := paste0(item_final, "")]

# Combine all unique node names
all_nodes <- unique(c(links1$item_origin, links1$continent_origin, 
                      links2$continent_origin, links2$continent_intermed,
                      links3$continent_intermed, links3$item_group_intermed,
                      links4$item_group_intermed, links4$item_group_final))
nodes <- data.frame(name = all_nodes)

# Create the Links data frame
links <- links1[, .(source = match(item_origin, all_nodes) - 1,
                    target = match(continent_origin, all_nodes) - 1,
                    value = value)]
links <- rbind(links, links2[, .(source = match(continent_origin, all_nodes) - 1,
                                 target = match(continent_intermed, all_nodes) - 1,
                                 value = value)])
links <- rbind(links, links3[, .(source = match(continent_intermed, all_nodes) - 1,
                                 target = match(item_group_intermed, all_nodes) - 1,
                                 value = value)])
links <- rbind(links, links4[, .(source = match(item_group_intermed, all_nodes) - 1,
                                 target = match(item_group_final, all_nodes) - 1,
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




