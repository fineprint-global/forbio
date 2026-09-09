# Footprint functions

agg <- function(x) { 
  x <- as.matrix(x) %*% sapply(unique(colnames(x)),"==",colnames(x))
  return(x) }


# define RM function --------------------------------------------------------------
RM <- function(L_inverse=L, extension, data_vector, indicator, area) {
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
  
  if (area == "EU27") {
    results[iso_origin %in% regions[EU==TRUE, iso3c], `:=`(continent_origin = area)]
    results[iso_final  %in% regions[EU==TRUE, iso3c], `:=`(continent_final  = area)]
  } else if (area %in% unique(regions$continent)) {
    # area is a CONTINENT code (e.g. "ASI", "LAM", "NAM"...) - relabel by continent match
    iso_set <- regions[continent == area, iso3c]
    results[iso_origin %in% iso_set, continent_origin := area]
    results[iso_final  %in% iso_set, continent_final  := area]
  } else {
    # area is a single COUNTRY name (original behaviour)
    iso <- regions[area == unique(results$country), iso3c]
    results[iso_origin == iso, continent_origin := country]
    results[iso_final  == iso, continent_final  := country]
  }
  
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


# sankey functions
sankey <- function(results, ext){
  data <- results[extension %like% ext,]
  
  # Create the Links data frame
  links1 <- data[, .(value = sum(value)), by = .(item_origin, continent_origin)]
  links2 <- data[, .(value = sum(value)), by = .(continent_origin, continent_final)]
  links3 <- data[, .(value = sum(value)), by = .(continent_final, item_final)]
  links4 <- data[, .(value = sum(value)), by = .(item_final)]
  links4[, consumer := unique(data$country)]
  
  links1[, item_origin := paste0(item_origin, " ")]
  links1[, continent_origin := paste0(continent_origin, " ")]
  links2[, continent_origin := paste0(continent_origin, " ")]
  links4[, consumer := paste0(consumer, "  ")]
  
  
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
                          fontSize = 15, nodeWidth = 100, fontFamily = "Calibri",
                          LinkGroup = "color", NodeGroup = "color", iterations = 0,
                          margin = list("center"=0),
                          width = 1500, height = 600,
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
  
  sankey
  
}
