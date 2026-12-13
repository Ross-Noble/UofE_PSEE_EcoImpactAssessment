rm(list = ls())
library(sf)
library(patchwork) #allows plots to present on the same figure
library(tidyverse)

#load in the habitat polygons
habitat <- st_read("C:/Users/Ross Noble/CodeDirectories/UofE_PSEE_EcoImpactAssessment/Data/Spatial_Sites/Phase_1_Habitat/Phase1_Habitat_Polygons.shp")

# Make polygon geometries valid 
habitat <- st_make_valid(habitat)

#calculate the area (in sq. meters) of the polygons from the geometry
habitat <- habitat %>%
  mutate(area_m2 = as.numeric(st_area(.)))

#aggregate by habitat code and site
habitat_summary <- habitat %>%
  st_drop_geometry() %>%
  group_by(Site, Phase1_cod) %>%
  summarise(total_area = sum(area_m2, na.rm = TRUE), .groups = "drop") %>%
  group_by(Site) %>%
  mutate(
    proportion = total_area / sum(total_area),
    percent_label = scales::percent(proportion, accuracy = 0.1)
  ) %>%
  ungroup()

# check result
print(habitat_summary, n = 50)

#write.csv(habitat_summary, "C:/Users/Ross Noble/CodeDirectories/UofE_PSEE_EcoImpactAssessment/Data/Survey_Data/processed_data/Habitat_Polygon_Summary_proportions.csv")

#split into north and south site
north <- habitat_summary %>% filter(Site == "North")
south <- habitat_summary %>% filter(Site == "South")

#AI assisted color code lookup for JNCC Habitat codes and associated colors
# JNCC Phase 1 habitat colour convention lookup
jncc_colors <- c(
  "A1.1.1"      = "#006400",  # Broadleaved woodland - dark green
  "A1.3.1"      = "#228B22",  # Mixed woodland - mid green
  "A2.1"        = "#556B2F",  # Dense scrub - olive green
  "A2.2"        = "#6B8E23",  # Scattered scrub - olive green (lighter)
  "A2.1-C1.2"   = "#808000",  # Scrub/bracken mosaic
  "B1.2"        = "#FFD700",  # Semi-improved acid grassland - yellow
  "B1.2-C1"     = "#DAA520",  # Grassland/bracken mosaic
  "B1.2-C1.2"   = "#DAA520",
  "B1.2-E1.6.1" = "#BDB76B",  # Grassland/bog mosaic
  "B4"          = "#7CFC00",  # Improved grassland - bright green
  "B5"          = "#9ACD32",  # Marshy grassland
  "B6"          = "#ADFF2F",  # Poor semi-improved grassland
  "C1.1"        = "#CD853F",  # Continuous bracken - brown/tan
  "C1-A3.1"     = "#D2691E",
  "C1.2-D1.1"   = "#B8860B",
  "D1.1"        = "#8A2BE2",  # Dry dwarf shrub heath - purple
  "D2"          = "#9370DB",  # Wet dwarf shrub heath - lighter purple
  "D5"          = "#BA55D3",  # Dry heath/acid grassland mosaic
  "D6"          = "#C71585",  # Wet heath/acid grassland mosaic
  "E1.7"        = "#708090",  # Wet modified bog - grey
  "J3.6"        = "#000000",  # Built-up/bare - black
  "J4"          = "#A9A9A9"   # Bare ground - grey
)

# JNCC Phase 1 habitat name lookup (for legend labels)
jncc_names <- c(
  "A1.1.1"      = "Broad-Leaved Semi-Natural Woodland",
  "A1.3.1"      = "Mixed Semi-Natural Woodland",
  "A2.1"        = "Dense Scrub",
  "A2.2"        = "Scattered Scrub",
  "A2.1-C1.2"   = "Scrub/Bracken Mosaic",
  "B1.2"        = "Semi-Improved Acid Grassland",
  "B1.2-C1"     = "Grassland/Bracken Mosaic",
  "B1.2-C1.2"   = "Grassland/Bracken Mosaic",
  "B1.2-E1.6.1" = "Grassland/Bog Mosaic",
  "B4"          = "Improved Grassland",
  "B5"          = "Marshy Grassland",
  "B6"          = "Poor Semi-Improved Grassland",
  "C1.1"        = "Continuous Bracken",
  "C1-A3.1"     = "Bracken/Scrub Mosaic",
  "C1.2-D1.1"   = "Bracken/Heath Mosaic",
  "D1.1"        = "Dry Dwarf Shrub Heath",
  "D2"          = "Wet Dwarf Shrub Heath",
  "D5"          = "Dry Heath/Acid Grassland Mosaic",
  "D6"          = "Wet Heath/Acid Grassland Mosaic",
  "E1.7"        = "Wet Modified Bog",
  "J3.6"        = "Bare Ground (Other)",
  "J4"          = "Bare Ground"
)

#now make pie charts of the proportional habitat type areas
pie_north <- ggplot(north, aes(x = "", y = proportion, fill = Phase1_cod)) +
  geom_col(width = 1, color = "White") +
  coord_polar(theta = "y") +
  scale_fill_manual(values = jncc_colors, labels = paste(names(jncc_colors),jncc_names))+
  labs(title = "North Site - Proportional Habitat Cover",
       fill = "Habitat Type") +
  theme_void()

pie_south <- ggplot(south, aes(x = "", y = proportion, fill = Phase1_cod)) +
  geom_col(width = 1, color = "White") +
  coord_polar(theta = "y") +
  scale_fill_manual(values = jncc_colors, labels = paste(names(jncc_colors),jncc_names))+
  labs(title = "North Site - Proportional Habitat Cover",
       fill = "Habitat Type") +
  theme_void()

#then save the figures
outpath <- "C:/Users/Ross Noble/CodeDirectories/UofE_PSEE_EcoImpactAssessment/Outputs/Phase1_Figures"
#ggsave(file.path(outpath,"habitat_cover_pie_chart_north.png"),width = 10, height = 6, dpi = 300)
#ggsave(file.path(outpath,"habitat_cover_pie_chart_south.png"),width = 10, height = 6, dpi = 300)
