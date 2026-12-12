library(sf)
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