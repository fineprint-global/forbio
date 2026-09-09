library(tidyverse)
library(data.table)
library(Matrix)
library(networkD3)
library(paletteer)
library(tidytext)
library(rnaturalearth)
library(sf)
library(dplyr)
library(ggplot2)
source("R/16_footprint_functions.R")



# Read data ---------------------------------------------------------------------
io <- fread(file="/mnt/nfs_fineprint/tmp/forbio/io_labels.csv")
fd <- fread(file="/mnt/nfs_fineprint/tmp/forbio/fd_labels.csv")
regions <- fread(file="/mnt/nfs_fineprint/tmp/forbio/regions.csv")
Z <- readRDS("/mnt/nfs_fineprint/tmp/forbio/Z.rds")
Y <- readRDS("/mnt/nfs_fineprint/tmp/forbio/Y.rds")
X <- readRDS("/mnt/nfs_fineprint/tmp/forbio/X.rds")
E <- readRDS("/mnt/nfs_fineprint/tmp/forbio/E.rds")
items <- fread("inst/items.csv")[1:23]


################################################################################
#------------------------------MAIN RESULTS TABLE -----------------------------#
################################################################################


years <- c(1995, 2000, 2005, 2010, 2015, 2020, 2024)
extensions <- colnames(E[[as.character(years[1])]][, c(9,11,12,13,14,15,16,17,18,19)])

results <- data.table()

for (yr in years) {
  
  L  <- readRDS(paste0("/mnt/nfs_fineprint/tmp/forbio/L_", yr, ".rds"))
  L[L>20] <- 20
  Xi <- X[, as.character(yr)]
  Yi <- Y[[as.character(yr)]]
  Zi <- Z[[as.character(yr)]]
  Ei <- E[[as.character(yr)]]
  
  final_demand_eu27 <- rowSums(Yi[, fd$EU==TRUE])
  final_demand_eur  <- rowSums(Yi[, fd$continent=="EUR"])
  final_demand_asi  <- rowSums(Yi[, fd$continent=="ASI"])
  final_demand_afr  <- rowSums(Yi[, fd$continent=="AFR"])
  final_demand_nam  <- rowSums(Yi[, fd$continent=="NAM"])
  final_demand_lam  <- rowSums(Yi[, fd$continent=="LAM"])
  final_demand_oce  <- rowSums(Yi[, fd$continent=="OCE"])
  final_demand_row  <- rowSums(Yi[, fd$continent=="ROW"])
  
  fd_list <- list(
    EU27 = final_demand_eu27,
    EUR  = final_demand_eur,
    ASI  = final_demand_asi,
    AFR  = final_demand_afr,
    NAM  = final_demand_nam,
    LAM  = final_demand_lam,
    OCE  = final_demand_oce,
    ROW  = final_demand_row
  )
  
  for (area_name in names(fd_list)) {
    for (ext in extensions) {
      print(paste(yr, area_name, ext))
      RMC <- RM(L_inverse = L, extension = unlist(Ei[,..ext]) / Xi, data_vector = fd_list[[area_name]],
                indicator = "RMC", area = area_name)
      results <- rbindlist(list(results, RMC))
    }
  }
}

saveRDS(results, "output/biodiv_footprint_results/results_multiyears.rds")





################################################################################
#------------------------------ VISUALISATIONS --------------------------------#
################################################################################

results <- readRDS("output/biodiv_footprint_results/results_multiyears.rds")



#--------------- 3.3.1 Global Biodiversity Impact Trends ---------------# 

# Figure 1 ------------------------------------

# How the shares of the consumption totals develop over time
cons_footprint <- results %>% filter(country != "EU27") %>% 
  group_by(year, country, extension) %>% 
  summarise(value = sum(value)) %>% 
  mutate(year = factor(year)) %>% 
  filter(extension %in% c("ibif_LU_overall", "ibif_CO2_overall", "ibif_overall_total")) %>%
  mutate(
    # Rename country codes
    Continent = case_when(
      country == "AFR" ~ "Africa",
      country == "ASI" ~ "Asia",
      country == "EUR" ~ "Europe",
      country == "LAM" ~ "Latin America",
      country == "NAM" ~ "North America",
      country == "OCE" ~ "Oceania",
      country == "ROW" ~ "Rest of World",
      TRUE ~ country  
    ),
    # Rename extension codes
    extension = case_when(
      extension == "ibif_CO2_overall" ~ "CO2 (MSA·km²·yr)",
      extension == "ibif_LU_overall" ~ "Land Use (MSA·km²·yr)",
      extension == "ibif_overall_total" ~ "Total (MSA·km²·yr)",
      TRUE ~ extension  # Keep original if not matched
    )
  )
fig1<- ggplot(cons_footprint, aes(x = year, y = value, fill = Continent)) +
  geom_bar(stat = "identity") +
  facet_wrap(~extension, scales = "free_y") +
  scale_fill_manual(values = c(
    "Africa"        = "#D9636B",  # soft red
    "Asia"          = "#A97CB5",  # soft purple
    "Europe"        = "#7FB37E",  # soft green
    "Latin America" = "#E8C468",  # soft gold
    "North America" = "#E8A05C",  # soft orange
    "Oceania"       = "#6FA3C7",  # soft blue
    "Rest of World" = "#5FC2BE"   # soft turquoise
  )) +
  labs(
    title = "Biodiversity Impacts driven by Global Consumption, 1995-2024") +
  theme_minimal(base_size = 13) +
  theme(
    plot.title      = element_text(hjust = 0.5, face = "bold", size = 18, margin = margin(b = 10)),
    legend.title    = element_blank(),
    legend.position = "bottom",
    strip.text      = element_text(face = "bold", size = 12),
    panel.spacing   = unit(1.2, "lines"),
    axis.title.x    = element_blank(),
    axis.title.y    = element_blank()) +
  guides(fill = guide_legend(nrow = 1))

ggsave("output/graphs/fig1.png", fig1, width = 13, height = 7, dpi = 200)




#--------------- 3.3.2 Global Trade Flows  ---------------# 



# Figure 2 +3  ------------------------------------

#Production Shares (Domestic vs Trade) of top 15 country -----

# define year
yr <- 2024

L <- readRDS(paste0("/mnt/nfs_fineprint/tmp/forbio/L_",yr,".rds"))
Xi <- X[, as.character(yr)]
Yi <- Y[[as.character(yr)]]
Zi <- Z[[as.character(yr)]]
Ei <- E[[as.character(yr)]]


# calculate footprints ------------------------
ext_1 <- "ibif_overall_total"
extension_1 = unlist(Ei[,..ext_1]) / Xi
extension_1[!is.finite(extension_1)] <- 0
MP <- extension_1*L

# countries <- c("CHN", "USA", "RUS", "CAN", "IND", "JPN", "SWE", "BRA", "FIN", "DEU", "POL", "IDN", "UKR", "ETH", "VNM")
countries <- regions$iso3c

results1 <- data.table()

for(area in countries){
  print(area)
  final_demand <- rowSums(Yi[, fd$iso3c==area])
  FP <- t(t(MP) * final_demand)
  colnames(FP) <- rownames(FP) <- short_index <- paste0(io$iso3c, "_", io$item)
  FP <- as(FP, "TsparseMatrix")
  data <- data.table(origin = rownames(FP)[FP@i + 1], target = colnames(FP)[FP@j + 1], value = FP@x)
  data[,`:=`(iso_origin = str_sub(origin, 1, 3),
             item_origin = str_sub(origin, 5, 100),
             iso_final = str_sub(target, 1, 3),
             item_final = str_sub(target, 5, 100),
             country = area,
             year = yr,
             extension_1 = ext_1,
             value = value)]
  
  data[iso_origin != area, iso_origin := "imports"]
  data[iso_origin == area, iso_origin := "domestic"]
  data <- data %>%
    mutate(value = round(value)) %>% 
    filter(value > 0) %>% 
    group_by(iso_origin, country) %>% 
    summarise(value = sum(value, na.rm = TRUE)) %>% 
    ungroup()
  results1 <- rbind(results1, data)
}

results1 <- results1 %>% spread(iso_origin, value) %>% mutate(total_footprint = domestic + imports) %>% 
  mutate(import_share = round(imports / total_footprint * 100, 2))



# Import Shares for Top 10 consuming countries 

plot_abs <- results1 %>%
  arrange(desc(total_footprint)) %>%
  head(10) %>%
  mutate(country = factor(country, levels = country)) %>%
  pivot_longer(c(domestic, imports),
               names_to = "source_type", values_to = "value") %>%
  mutate(source_type = factor(recode(source_type,
                                     domestic = "Domestic", imports = "Imported"),
                              levels = c("Imported", "Domestic")))

fig2 <- ggplot(plot_abs, aes(x = country, y = value, fill = source_type)) +
  geom_col(width = 0.7) +
  geom_text(data = subset(plot_abs, source_type == "Imported"),
            aes(y = total_footprint,
                label = paste0(round(import_share, 1), "%")),
            vjust = -0.6, size = 3.3, colour = "#C0392B", fontface = "bold") +
  scale_fill_manual(values = c("Domestic" = "#00BFC4", "Imported" = "#F8766D"),
                    breaks = c("Domestic", "Imported"),
                    name = "Source of Supply") +
  scale_y_continuous(labels = scales::comma,
                     expand = expansion(mult = c(0, 0.08))) +
  labs(title = " Consumption based footprint - top 20 Countries",
       x = "Consuming Country", y = "Footprint (units)") +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", size = 16, margin = margin(b = 12)),
    axis.title.x = element_text(margin = margin(t = 10), face = "bold"),
    axis.title.y = element_text(margin = margin(r = 10), face = "bold"),
    axis.text.x = element_text(size = 10, angle = 45, hjust = 1),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  )
fig2

ggsave("output/graphs/fig2.png", fig2, width = 12, height = 7, dpi = 200)


# Import Shares for EU27

eu27 <- c("AUT","BEL","BGR","HRV","CYP","CZE","DNK","EST","FIN","FRA","DEU",
          "GRC","HUN","IRL","ITA","LVA","LTU","LUX","MLT","NLD","POL","PRT",
          "ROU","SVK","SVN","ESP","SWE")

plot_eu <- results1 %>%
  filter(country %in% eu27) %>%
  arrange(desc(total_footprint)) %>%
  mutate(country = factor(country, levels = country)) %>%
  pivot_longer(c(domestic, imports),
               names_to = "source_type", values_to = "value") %>%
  mutate(source_type = factor(recode(source_type,
                                     domestic = "Domestic", imports = "Imported"),
                              levels = c("Imported", "Domestic")))

fig3 <- ggplot(plot_eu, aes(x = country, y = value, fill = source_type)) +
  geom_col(width = 0.7) +
  geom_text(data = subset(plot_eu, source_type == "Imported"),
            aes(y = total_footprint, label = paste0(round(import_share), "%")),
            vjust = -0.6, size = 3, colour = "#C0392B", fontface = "bold") +
  scale_fill_manual(values = c("Domestic" = "#00BFC4", "Imported" = "#F8766D"),
                    breaks = c("Domestic", "Imported"),
                    name = "Source of Supply") +
  scale_y_continuous(labels = scales::comma,
                     expand = expansion(mult = c(0, 0.08))) +
  labs(title = "EU27 Member States",
       x = NULL, y = "Footprint (units)") +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", size = 16, margin = margin(b = 4)),
    plot.subtitle = element_text(colour = "grey35", margin = margin(b = 12)),
    axis.title.y = element_text(margin = margin(r = 10), face = "bold"),
    axis.text.x = element_text(size = 9, angle = 45, hjust = 1),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  )
fig3
ggsave("output/graphs/fig3.png", fig3, width = 12, height = 7, dpi = 200)


# Figure 4 (global sankey) ------------------------------------

#sanky -----------------

sankey_global <- function(results, ext,
                          column_labels = c("Raw Material", "Origin Continent", 
                                            "Processing Continent", "Final Product", 
                                            "Consumption Continent"),
                          main_title = "Total Biodiversity Footprint Embodied in Global Consumption"){
  data <- results[extension %like% ext & country != "EU27" & year == 2024 ,  ]   # <- fixed: extension, not indicator
  
  links0 <- data[, .(value = sum(value)), by = .(item_origin, continent_origin)]
  links1 <- data[, .(value = sum(value)), by = .(continent_origin, continent_final)]
  links2 <- data[, .(value = sum(value)), by = .(continent_final, item_final)]
  links3 <- data[, .(value = sum(value)), by = .(item_final, country)]
  
  links0[, item_origin := paste0(item_origin, " ")]
  links0[, continent_origin := paste0(continent_origin, "  ")]
  links1[, continent_origin := paste0(continent_origin, "  ")]
  links1[, continent_final := paste0(continent_final, "   ")]
  links2[, continent_final := paste0(continent_final, "   ")]
  links2[, item_final := paste0(item_final, "    ")]
  links3[, item_final := paste0(item_final, "    ")]
  links3[, country := paste0(country, "     ")]
  
  all_nodes <- unique(c(links0$item_origin, links0$continent_origin,
                        links1$continent_origin, links1$continent_final,
                        links2$continent_final, links2$item_final,
                        links3$item_final, links3$country))
  nodes <- data.frame(name = all_nodes)
  
  links <- links0[, .(source = match(item_origin, all_nodes) - 1,
                      target = match(continent_origin, all_nodes) - 1, value = value)]
  links <- rbind(links, links1[, .(source = match(continent_origin, all_nodes) - 1,
                                   target = match(continent_final, all_nodes) - 1, value = value)])
  links <- rbind(links, links2[, .(source = match(continent_final, all_nodes) - 1,
                                   target = match(item_final, all_nodes) - 1, value = value)])
  links <- rbind(links, links3[, .(source = match(item_final, all_nodes) - 1,
                                   target = match(country, all_nodes) - 1, value = value)])
  
  links[, source := as.integer(source)]
  links[, target := as.integer(target)]
  
  node_stage <- fcase(
    nodes$name %in% unique(links0$item_origin),       1,
    nodes$name %in% unique(links0$continent_origin),  2,
    nodes$name %in% unique(links1$continent_final),   3,
    nodes$name %in% unique(links2$item_final),        4,
    nodes$name %in% unique(links3$country),           5,
    default = 2
  )
  
  base_name <- trimws(nodes$name)
  unique_entities <- unique(base_name)
  n_entities <- length(unique_entities)
  entity_palette <- grDevices::colorRampPalette(
    c("#2A9D8F", "#F4A261", "#E85D75", "#7B2CBF", "#D81159",
      "#4C956C", "#F9844A", "#277DA1", "#F94144", "#9C89B8",
      "#43AA8B", "#F3722C", "#577590", "#BC4B51", "#6A994E")
  )(n_entities)
  entity_color <- setNames(entity_palette, unique_entities)
  entity_lookup <- setNames(as.list(entity_color[base_name]), nodes$name)
  
  label_font <- "Helvetica, Arial, sans-serif"
  node_font_size <- 15
  bottom_font_size <- 18
  plot_width  <- 1500
  plot_height <- 900
  
  label_line1 <- sub(" .*$", "", column_labels)
  label_line2 <- sub("^\\S+ ", "", column_labels)
  
  sk <- sankeyNetwork(Links = links, Nodes = nodes,
                      Source = "source", Target = "target",
                      Value = "value", NodeID = "name",
                      fontSize = node_font_size, fontFamily = label_font,
                      nodeWidth = 14, nodePadding = 24,
                      width = plot_width, height = plot_height,
                      margin = list(top = 100, right = 220, bottom = 100, left = 220),
                      iterations = 64)
  
  htmlwidgets::onRender(sk, sprintf('
    function(el, x) {
      var entityLookup = %s;

      d3.selectAll(".node rect").each(function(d) {
        var col = entityLookup[d.name] || "#B0B0B0";
        d3.select(this).style("fill", col).style("fill-opacity", 0.95);
      });

      d3.selectAll(".link").each(function(d) {
        var col = entityLookup[d.source.name] || "#B0B0B0";
        d3.select(this).style("stroke", col).style("stroke-opacity", 0.55);
      });

      var stageLookup = %s;
      var node = d3.selectAll(".node");
      var stageXs = {1: [], 2: [], 3: [], 4: [], 5: []};
      var containerRect = el.getBoundingClientRect();

      node.each(function(d) {
        var g = d3.select(this);
        var txt = g.select("text");
        var rectNode = g.select("rect");
        var rectWidth = +rectNode.attr("width");
        var rectHeight = +rectNode.attr("height");

        txt.attr("text-anchor", "middle")
           .attr("x", rectWidth / 2)
           .attr("y", rectHeight / 2)
           .attr("dy", "0.35em")
           .attr("font-family", "%s")
           .attr("font-size", "%dpx")
           .attr("font-weight", 600)
           .attr("fill", "#222");

        var bbox = txt.node().getBBox();

        g.insert("rect", "text")
          .attr("class", "label-pill")
          .attr("x", bbox.x - 10)
          .attr("y", bbox.y - 5)
          .attr("width", bbox.width + 20)
          .attr("height", bbox.height + 10)
          .attr("rx", (bbox.height + 10) / 2)
          .attr("ry", (bbox.height + 10) / 2)
          .attr("fill", "white")
          .attr("fill-opacity", 0.95)
          .attr("stroke", "#333")
          .attr("stroke-width", 1);

        txt.raise();

        var realRect = rectNode.node().getBoundingClientRect();
        var centerX = (realRect.left + realRect.right) / 2 - containerRect.left;

        var st = stageLookup[d.name];
        if (st && stageXs[st]) stageXs[st].push(centerX);
      });

      var stageCenters = [1,2,3,4,5].map(function(s) {
        var xs = stageXs[s];
        if (!xs.length) return null;
        return xs.reduce(function(a,b){return a+b;}, 0) / xs.length;
      });

      d3.select(el).insert("div", ":first-child")
        .style("width", "100%%")
        .style("text-align", "center")
        .style("font-family", "%s")
        .style("font-size", "20px")
        .style("font-weight", "bold")
        .style("color", "#111")
        .style("margin-bottom", "10px")
        .text("%s");

      var overlay = d3.select(el).append("div")
        .style("position", "relative")
        .style("width", "100%%")
        .style("height", "28px")
        .style("margin-top", "1px");

      var line1 = %s;
      var line2 = %s;

      [0,1,2,3,4].forEach(function(idx) {
        if (stageCenters[idx] === null) return;

        var wrapper = overlay.append("div")
          .style("position", "absolute")
          .style("left", stageCenters[idx] + "px")
          .style("transform", "translateX(-50%%)")
          .style("text-align", "center")
          .style("font-family", "%s")
          .style("font-size", "%dpx")
          .style("font-weight", "bold")
          .style("color", "#111")
          .style("line-height", "1.1");

        wrapper.append("div").text(line1[idx]);
        wrapper.append("div").text(line2[idx]);
      });
    }
  ', jsonlite::toJSON(entity_lookup, auto_unbox = TRUE),
                                    jsonlite::toJSON(setNames(as.list(as.integer(node_stage)), nodes$name), auto_unbox = TRUE),
                                    label_font, node_font_size,
                                    label_font, main_title,
                                    jsonlite::toJSON(label_line1), jsonlite::toJSON(label_line2),
                                    label_font, bottom_font_size))
}

fig4 <- sankey_global(results, ext = "ibif_overall_total")
fig4 

ggsave( "output/graphs/fig4.png",fig4 ,width = 20,height = 14,dpi = 300)





# Figure 5 -----------------


# impacts by item 

item_impact_time <- results %>%
  filter(
    country %in% c("AFR", "ASI", "EUR", "LAM", "NAM", "OCE"),
    year %in% c(1995, 2000, 2005, 2010, 2015, 2020, 2024),
    extension == "ibif_overall_total"
  ) %>%
  group_by(country, year, item_final) %>%
  summarise(
    value = sum(value),
    .groups = "drop"
  ) %>%
  mutate(
    Continent = case_when(
      country == "AFR" ~ "Africa",
      country == "ASI" ~ "Asia",
      country == "EUR" ~ "Europe",
      country == "LAM" ~ "Latin America",
      country == "NAM" ~ "North America",
      country == "OCE" ~ "Oceania"
    )
  ) %>%
  group_by(Continent, year) %>%
  mutate(
    share = value / sum(value)
  ) %>%
  ungroup() %>%
  mutate(
    Continent = factor(
      Continent,
      levels = c("Africa", "Asia", "Europe", "Latin America","North America", "Oceania")
    ),
    year = factor(
      year,
      levels = c(1995, 2000, 2005, 2010, 2015, 2020, 2024)
    )
  )

fig5 <- ggplot(
  item_impact_time,
  aes(
    x = year,
    y = share,
    fill = item_final
  )
) +
  geom_col(
    width = 0.7,
    color = "white",
    linewidth = 0.15
  ) +
  facet_wrap(
    ~Continent,
    ncol = 2,
    scales = "free_x"   # forces x-axis text to appear on every panel, not just the bottom row
  ) +
  paletteer::scale_fill_paletteer_d("miscpalettes::pastel") +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    limits = c(0, 1),
    expand = c(0, 0)
  ) +
  labs(
    title = "Share of total impact by Wood Product",
    subtitle = "Driven by EU27 Consumption 1995-2024",
    x = "",
    y = "Share of total impact",
    fill = "Wood product"
  ) +
  guides(fill = guide_legend(override.aes = list(size = 5))) +
  theme_minimal() +
  theme(
    plot.margin = margin(t = 25, r = 25, b = 25, l = 25),   # bigger outer margins
    panel.spacing = unit(1.5, "lines"),                      # more space between facet panels
    plot.title = element_text(
      hjust = 0.5,
      face = "bold",
      size = 25,
      margin = margin(b = 8)
    ),
    plot.subtitle = element_text(
      hjust = 0.5,
      size = 16,
      margin = margin(b = 20)
    ),
    axis.text.x = element_text(
      angle = 45,
      hjust = 1,
      size = 12
    ),
    axis.text.y = element_text(
      size = 14
    ),
    axis.title.y = element_text(
      size = 16,
      face = "bold",
      margin = margin(r = 10)
    ),
    strip.text = element_text(
      face = "bold",
      size = 13,
      margin = margin(b = 8, t = 4)
    ),
    legend.title = element_text(
      face = "bold",
      size = 16
    ),
    legend.text = element_text(
      size = 13
    ),
    legend.key.size = unit(1.2, "lines"),
    legend.position = "bottom",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  )

fig5

ggsave( "output/graphs/fig5.png",fig5,width = 15,height = 20,dpi = 300)


 
#--------------- 3.3.3 EU27 Biodiversity Impact Trends  ---------------# 


# Figure 6:  Footpring Map  -----------------------------------

# Get world data for world map
world <- ne_countries(scale = "small", returnclass = "sf") %>%
  filter(geounit != "Antarctica")

cons_by_area_2 <- results %>% 
  filter(country != "EU27" & year == 2024) %>% 
  filter(extension == "ibif_LU_overall") %>% 
  group_by(iso_final, extension) %>% 
  summarise(value = sum(value), .groups = "drop") %>%
  mutate(
    total_extension = sum(value),
    share_percent = value / total_extension * 100
  ) %>%
  arrange(desc(value))

# Join directly with ISO codes
cons_by_area_2 <- world %>%
  left_join(
    cons_by_area_2,
    by = c("iso_a3_eh" = "iso_final")
  )

fig6_1 <- ggplot(cons_by_area_2) +
  geom_sf(aes(fill = value), color = "black", linewidth = 0.1) +
  coord_sf(crs = "+proj=robin") +
  scale_fill_viridis_c(
    option = "viridis",
    direction = -1,
    trans = "log10",
    na.value = "grey90",
    name = "(MSA·km²·yr)",
    labels = scales::label_scientific(digits = 2),
    guide = guide_colorbar(
      title.position = "top", title.hjust = 0.5,
      barwidth = unit(8, "cm"), barheight = unit(0.5, "cm")
    )
  ) +
  labs(title = "Total Land Use Impacts \ndriven by EU27 Consumption in 2024") +
  theme_void() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 17, margin = margin(b = 12)),
    plot.margin = margin(t = 4, r = 2, b = 0, l = 2),
    legend.position = "bottom",
    legend.justification = "center",
    legend.box.just = "center",
    legend.title = element_text(size = 12, face = "bold", hjust = 0.5),
    legend.text = element_text(size = 10, hjust = 0.5)
  )



cons_by_area_3 <- results %>% 
  filter(country != "EU27" & year == 2024) %>% 
  filter(extension == "ibif_CO2_overall") %>% 
  group_by(iso_final, extension) %>% 
  summarise(value = sum(value), .groups = "drop") %>%
  mutate(
    total_extension = sum(value),
    share_percent = value / total_extension * 100
  ) %>%
  arrange(desc(value))

# Join directly with ISO codes
cons_by_area_3 <- world %>%
  left_join(
    cons_by_area_3,
    by = c("iso_a3_eh" = "iso_final"))

fig6_2 <- ggplot(cons_by_area_3) +
  geom_sf(aes(fill = value), color = "black", linewidth = 0.1) +
  coord_sf(crs = "+proj=robin") +
  scale_fill_viridis_c(
    option = "viridis",
    direction = -1,
    trans = "log10",
    na.value = "grey90",
    name = "(MSA·kg·yr)",
    labels = scales::label_scientific(digits = 2),
    guide = guide_colorbar(
      title.position = "top", title.hjust = 0.5,
      barwidth = unit(8, "cm"), barheight = unit(0.5, "cm")
    )
  ) +
  labs(title = "Total CO2 Impacts \ndriven by EU27 Consumption in 2024") +
  theme_void() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 17, margin = margin(b = 12)),
    plot.margin = margin(t = 4, r = 2, b = 0, l = 2),
    legend.position = "bottom",
    legend.justification = "center",
    legend.box.just = "center",
    legend.title = element_text(size = 12, face = "bold", hjust = 0.5),
    legend.text = element_text(size = 10, hjust = 0.5)
  )


###combined maps -----------------------------------------------------------------

# Remove the legends from the individual maps
fig6_1_no_legend <- fig6_1 +
  theme(
    legend.position = "none")

fig6_2_no_legend <- fig6_2 +
  theme(
    legend.position = "none")

# Extract the legend from fig3
legend <- cowplot::get_legend(
  fig6_1 +
    theme(
      legend.position = "bottom",
      legend.justification = "center"))

# Combine the two maps vertically
maps <- fig6_1_no_legend / fig6_2_no_legend +
  plot_layout(ncol = 1, heights = c(1, 1))

# Add the single legend at the bottom
fig6 <- cowplot::plot_grid(maps,legend,
                           ncol = 1,
                           rel_heights = c(1, 0.12))

fig6

ggsave( "output/graphs/fig6.png",fig6,width = 11,height = 14,dpi = 300)





# Figure 7 (sankey EU27) -------------------------------------



sk_eu27 <- function(results, ext,
                    column_labels = c("Raw Material", "Origin Continent", 
                                      "Processing Continent", "Final Product", 
                                      "Consumption Continent"),
                    main_title = "Total Biodiversity Footprint Embodied in EU27 Consumption"){
  data <- results[extension %like% ext & country == "EU27"& year == 2024, ]   # <- keep ONLY EU27 rows
  
  links0 <- data[, .(value = sum(value)), by = .(item_origin, continent_origin)]
  links1 <- data[, .(value = sum(value)), by = .(continent_origin, continent_final)]
  links2 <- data[, .(value = sum(value)), by = .(continent_final, item_final)]
  links3 <- data[, .(value = sum(value)), by = .(item_final, country)]
  
  links0[, item_origin := paste0(item_origin, " ")]
  links0[, continent_origin := paste0(continent_origin, "  ")]
  links1[, continent_origin := paste0(continent_origin, "  ")]
  links1[, continent_final := paste0(continent_final, "   ")]
  links2[, continent_final := paste0(continent_final, "   ")]
  links2[, item_final := paste0(item_final, "    ")]
  links3[, item_final := paste0(item_final, "    ")]
  links3[, country := paste0(country, "     ")]
  
  all_nodes <- unique(c(links0$item_origin, links0$continent_origin,
                        links1$continent_origin, links1$continent_final,
                        links2$continent_final, links2$item_final,
                        links3$item_final, links3$country))
  nodes <- data.frame(name = all_nodes)
  
  links <- links0[, .(source = match(item_origin, all_nodes) - 1,
                      target = match(continent_origin, all_nodes) - 1, value = value)]
  links <- rbind(links, links1[, .(source = match(continent_origin, all_nodes) - 1,
                                   target = match(continent_final, all_nodes) - 1, value = value)])
  links <- rbind(links, links2[, .(source = match(continent_final, all_nodes) - 1,
                                   target = match(item_final, all_nodes) - 1, value = value)])
  links <- rbind(links, links3[, .(source = match(item_final, all_nodes) - 1,
                                   target = match(country, all_nodes) - 1, value = value)])
  
  links[, source := as.integer(source)]
  links[, target := as.integer(target)]
  
  node_stage <- fcase(
    nodes$name %in% unique(links0$item_origin),       1,
    nodes$name %in% unique(links0$continent_origin),  2,
    nodes$name %in% unique(links1$continent_final),   3,
    nodes$name %in% unique(links2$item_final),        4,
    nodes$name %in% unique(links3$country),           5,
    default = 2
  )
  
  base_name <- trimws(nodes$name)
  unique_entities <- unique(base_name)
  n_entities <- length(unique_entities)
  entity_palette <- grDevices::colorRampPalette(
    c("#2A9D8F", "#F4A261", "#E85D75", "#7B2CBF", "#D81159",
      "#4C956C", "#F9844A", "#277DA1", "#F94144", "#9C89B8",
      "#43AA8B", "#F3722C", "#577590", "#BC4B51", "#6A994E")
  )(n_entities)
  entity_color <- setNames(entity_palette, unique_entities)
  entity_lookup <- setNames(as.list(entity_color[base_name]), nodes$name)
  
  label_font <- "Helvetica, Arial, sans-serif"
  node_font_size <- 15
  bottom_font_size <- 18
  plot_width  <- 1500
  plot_height <- 900
  
  label_line1 <- sub(" .*$", "", column_labels)
  label_line2 <- sub("^\\S+ ", "", column_labels)
  
  sk <- sankeyNetwork(Links = links, Nodes = nodes,
                      Source = "source", Target = "target",
                      Value = "value", NodeID = "name",
                      fontSize = node_font_size, fontFamily = label_font,
                      nodeWidth = 14, nodePadding = 24,
                      width = plot_width, height = plot_height,
                      margin = list(top = 100, right = 220, bottom = 100, left = 220),
                      iterations = 64)
  
  htmlwidgets::onRender(sk, sprintf('
    function(el, x) {
      var entityLookup = %s;

      d3.selectAll(".node rect").each(function(d) {
        var col = entityLookup[d.name] || "#B0B0B0";
        d3.select(this).style("fill", col).style("fill-opacity", 0.95);
      });

      d3.selectAll(".link").each(function(d) {
        var col = entityLookup[d.source.name] || "#B0B0B0";
        d3.select(this).style("stroke", col).style("stroke-opacity", 0.55);
      });

      var stageLookup = %s;
      var node = d3.selectAll(".node");
      var stageXs = {1: [], 2: [], 3: [], 4: [], 5: []};
      var containerRect = el.getBoundingClientRect();

      node.each(function(d) {
        var g = d3.select(this);
        var txt = g.select("text");
        var rectNode = g.select("rect");
        var rectWidth = +rectNode.attr("width");
        var rectHeight = +rectNode.attr("height");

        txt.attr("text-anchor", "middle")
           .attr("x", rectWidth / 2)
           .attr("y", rectHeight / 2)
           .attr("dy", "0.35em")
           .attr("font-family", "%s")
           .attr("font-size", "%dpx")
           .attr("font-weight", 600)
           .attr("fill", "#222");

        var bbox = txt.node().getBBox();

        g.insert("rect", "text")
          .attr("class", "label-pill")
          .attr("x", bbox.x - 10)
          .attr("y", bbox.y - 5)
          .attr("width", bbox.width + 20)
          .attr("height", bbox.height + 10)
          .attr("rx", (bbox.height + 10) / 2)
          .attr("ry", (bbox.height + 10) / 2)
          .attr("fill", "white")
          .attr("fill-opacity", 0.95)
          .attr("stroke", "#333")
          .attr("stroke-width", 1);

        txt.raise();

        var realRect = rectNode.node().getBoundingClientRect();
        var centerX = (realRect.left + realRect.right) / 2 - containerRect.left;

        var st = stageLookup[d.name];
        if (st && stageXs[st]) stageXs[st].push(centerX);
      });

      var stageCenters = [1,2,3,4,5].map(function(s) {
        var xs = stageXs[s];
        if (!xs.length) return null;
        return xs.reduce(function(a,b){return a+b;}, 0) / xs.length;
      });

      d3.select(el).insert("div", ":first-child")
        .style("width", "100%%")
        .style("text-align", "center")
        .style("font-family", "%s")
        .style("font-size", "20px")
        .style("font-weight", "bold")
        .style("color", "#111")
        .style("margin-bottom", "10px")
        .text("%s");

      var overlay = d3.select(el).append("div")
        .style("position", "relative")
        .style("width", "100%%")
        .style("height", "28px")
        .style("margin-top", "1px");

      var line1 = %s;
      var line2 = %s;

      [0,1,2,3,4].forEach(function(idx) {
        if (stageCenters[idx] === null) return;

        var wrapper = overlay.append("div")
          .style("position", "absolute")
          .style("left", stageCenters[idx] + "px")
          .style("transform", "translateX(-50%%)")
          .style("text-align", "center")
          .style("font-family", "%s")
          .style("font-size", "%dpx")
          .style("font-weight", "bold")
          .style("color", "#111")
          .style("line-height", "1.1");

        wrapper.append("div").text(line1[idx]);
        wrapper.append("div").text(line2[idx]);
      });
    }
  ', jsonlite::toJSON(entity_lookup, auto_unbox = TRUE),
                                    jsonlite::toJSON(setNames(as.list(as.integer(node_stage)), nodes$name), auto_unbox = TRUE),
                                    label_font, node_font_size,
                                    label_font, main_title,
                                    jsonlite::toJSON(label_line1), jsonlite::toJSON(label_line2),
                                    label_font, bottom_font_size))
}

fig7 <- sk_eu27(results, ext = "ibif_overall_total")
fig7

ggsave( "output/graphs/fig7.png",fig7,width = 20,height = 14,dpi = 300)




# Figure 8 ---------------------------------------





# sum by original item (production), and "country" continent for 2024 (production footprint)
item_prod_footprint <- results %>% 
  filter(country != "EU27" & year == 2024) %>% 
  group_by(continent_origin, item_origin, extension) %>% 
  summarise(value = sum(value), .groups = "drop") %>% 
  filter(extension %in% c("ibif_LU_overall", "ibif_CO2_overall", "ibif_overall_total")) %>%
  mutate(
    Continent = case_when(
      continent_origin == "AFR" ~ "Africa",
      continent_origin == "ASI" ~ "Asia",
      continent_origin == "EUR" ~ "Europe",
      continent_origin == "LAM" ~ "Latin America",
      continent_origin == "NAM" ~ "North America",
      continent_origin == "OCE" ~ "Oceania",
      continent_origin == "ROW" ~ "Rest of World",
      TRUE ~ continent_origin
    ),
    extension = case_when(
      extension == "ibif_CO2_overall" ~ "Impact - CO2 (MSA·kg·yr)",
      extension == "ibif_LU_overall" ~ "Impact - Land Use (MSA·km²·yr)",
      extension == "ibif_overall_total" ~ "Impact - Total (MSA·km²·yr)",
      TRUE ~ extension
    )
  )

# as absolutes...
ggplot(item_prod_footprint, aes(x = Continent, y = value, fill = item_origin)) + 
  geom_bar(stat = "identity") +  # position = "fill" converts to proportions
  facet_wrap(~extension, scales = "free") + 
  theme_minimal() + 
  labs(x = "", y = "Absolute impacts") +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1)) +
  scale_fill_manual(values = c("#BFCDD9FF", "#A89E5EFF", "#6C568CFF")) +
  theme(legend.position = "bottom", legend.title = element_blank())

# but as a percentage it might be easier to interpret
fig7<- ggplot(item_prod_footprint, aes(x = Continent, y = value, fill = item_origin)) + 
  geom_bar(stat = "identity", position = "fill") +
  facet_wrap(~extension, scales = "free") + 
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = c("#BFCDD9FF", "#A89E5EFF", "#6C568CFF")) +  # soft, brighter orange / blue / green
  labs(
    title = "Production Footprint Shares by Item Origin (2024)",
    x = "", 
    y = "Shares of total"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 17, margin = margin(b = 12)),
    axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1),
    strip.text = element_text(face = "bold", size = 12),
    legend.position = "bottom", 
    legend.title = element_blank()
  )

fig7
ggsave( "output/graphs/fig7.png",fig7,width = 20,height = 14,dpi = 300)





################################################################################
#-------------------------- Report: Synthesis Results -------------------------#
################################################################################



yr <- 2024

L  <- readRDS(paste0("/mnt/nfs_fineprint/tmp/forbio/L_", yr, ".rds"))
L[L>20] <- 20
Xi <- X[, as.character(yr)]
Yi <- Y[[as.character(yr)]]
Zi <- Z[[as.character(yr)]]
Ei <- E[[as.character(yr)]]

extensions <- colnames(Ei[, c(13,16,19)])

final_demand_eu <- rowSums(Yi[, fd$EU==TRUE])

results_syn <- data.table()

for (ext in extensions) {
  print(paste(yr, "EU27", ext))
  RMC <- RM(L_inverse = L, extension = unlist(Ei[,..ext]) / Xi, data_vector = final_demand_eu,
            indicator = "RMC", area = "EU27")
  results_syn <- rbindlist(list(results_syn, RMC))
}


results_syn <- dcast(
  results_syn,
  country + year + continent_origin + iso_origin + item_final ~ extension,
  value.var = "value",
  fun.aggregate = sum, na.rm = TRUE
)

setnames(results_syn,
         c("country", "iso_origin", "ibif_LU_overall", "ibif_CO2_overall", "ibif_overall_total"),
         c("demand", "iso3c", "ibif_land_plantation", "ibif_co2_eq", "ibif_total"))

# add country_origin by matching iso3c against regions
results_syn <- merge(
  results_syn,
  regions[, .(iso3c, country_origin = area)],
  by = "iso3c", all.x = TRUE, sort = FALSE
)

setcolorder(results_syn, c("year", "demand", "continent_origin", "iso3c", "country_origin",
                           "item_final", "ibif_land_plantation", "ibif_co2_eq", "ibif_total"))
setorder(results_syn, -ibif_total)


# save
fwrite(results_syn, "output/biodiv_footprint_results/EU_2023_biodiv_impacts.csv")



