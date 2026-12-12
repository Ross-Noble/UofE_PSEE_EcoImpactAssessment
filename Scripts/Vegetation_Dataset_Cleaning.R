library(tidyverse)
library(janitor)
library(lubridate)
library(readr)
library(stringr)

#read in data
north_path <- "C:/Users/Ross Noble/Downloads/event_ipt_VegGroup_v2(Associated Occurrences - North ).csv"
south_path <- "C:/Users/Ross Noble/Downloads/event_ipt_VegGroup_v2(Associated Occurances - South ^).csv"

north <- read.csv(north_path)
south <- read.csv(south_path)

#make the names match between the datasets
north <- north %>% clean_names()
south <- south %>% clean_names()

#check that column names match
intersect(names(north), names(south))

#check if any columns only exist in one file
setdiff(names(north), names(south)) #north has highest taxon rank
setdiff(names(south), names(north)) #south has feature_point and x

#remove columns from south that don't match north
south <- south[,-c(1,28)]

#add a site column before merging
north <- north %>% mutate(site = "north")
south <- south %>% mutate(site = "south")

#make coordinates numeric
north <- north %>% 
  mutate( decimal_latitude = as.numeric(decimal_latitude),
          decimal_longitude = as.numeric(decimal_longitude))
south <- south %>% 
  mutate( decimal_latitude = as.numeric(decimal_latitude),
          decimal_longitude = as.numeric(decimal_longitude))

# define a geographic bounding box for the dataset coordinates
lat <- c(55.60, 55.75)
lon <- c(-5.35, -5.10)

# flag rows outside this box or with missing coordinates
south <- south %>% mutate(
  coord_flag = case_when(
    is.na(decimal_latitude) | is.na(decimal_longitude) ~ "missing coordinates",
    decimal_latitude < lat[1] | decimal_latitude > lat[2] ~ "incorrect coordinates",
    decimal_longitude < lon[1] | decimal_longitude > lon[2] ~ "incorrect coordinates",
    TRUE ~ "ok"
    )
  )

north <- north %>% mutate(
  coord_flag = case_when(
    is.na(decimal_latitude) | is.na(decimal_longitude) ~ "missing coordinates",
    decimal_latitude < lat[1] | decimal_latitude > lat[2] ~ "incorrect coordinates",
    decimal_longitude < lon[1] | decimal_longitude > lon[2] ~ "incorrect coordinates",
    TRUE ~ "ok"
  )
)

#see which rows have bad coordinates
south %>% filter(coord_flag != "ok") #many for south
north %>% filter(coord_flag != "ok") #none for north

south_mappable <- south %>% filter(coord_flag == "ok")
north_mappable <- north %>% filter(coord_flag == "ok")

#save excluded rows for documentation
north <- north %>% mutate(
  across(c(kingdom, phylum, class, order, family), as.character)
)

excluded_rows <- bind_rows(
  south %>% filter(coord_flag != "ok"),
  north %>% filter(coord_flag != "ok")
                   )
outpath <- "C:/Users/Ross Noble/CodeDirectories/UofE_PSEE_EcoImpactAssessment/Data/Survey_Data/processed_data/"
#write.csv(excluded_rows, paste(outpath,"veg_excluded_coordinate_issues.csv"))

#check for differences before merging
setdiff(names(north_mappable), names(south_mappable))
setdiff(names(south_mappable), names(north_mappable))

vegetation_clean <- bind_rows(south_mappable,north_mappable)

#write_csv(vegetation_clean, paste(outpath,"vegetation_observations_clean.csv"))

#####################################################################################################
###################################### Bog Dataset Cleaning ##########################################
#####################################################################################################

bog_data <- read.csv("C:/Users/Ross Noble/CodeDirectories/UofE_PSEE_EcoImpactAssessment/Data/Survey_Data/raw_data/Bog_Phase1.csv")

# function to convert coordinates with direction "#### N" to signed decimal degrees "-####"
convert_coord <- function(coord) {
  value <- as.numeric(str_extract(coord, "[0-9.]+")) #extract the number
  direction <- str_extract(coord, "[NSEW]") #extract direction letter
  sign <- ifelse(direction %in% c("S","W"), -1, 1) #assign negative to south and west
  value * sign
}

#apply function to dataset coordinates
bog_data <- bog_data %>% 
  mutate(
    lat_clean = convert_coord(decimalLatitude),
    lon_clean = convert_coord(decimalLongitude)
    )

#check the results
head(bog_data %>% select(decimalLatitude, lat_clean, decimalLongitude, lon_clean))

#save cleaned CSV
#write.csv(bog_data, "C:/Users/Ross Noble/CodeDirectories/UofE_PSEE_EcoImpactAssessment/Data/Survey_Data/processed_data/bog_phase1_clean.csv")

####################################################################################################
###########################    Target Notes Layer                 ####################################
####################################################################################################

#create target note specific veg dataset
veg_notes <- vegetation_clean %>%
  filter(!is.na(target_notes), str_trim(target_notes) != "") %>%
  select(event_id, occurrence_id, site, habitat_type, 
         scientific_name, common_name, target_notes,
         decimal_latitude, decimal_longitude) %>%
  mutate(source = "vegetation")

bog_data <- bog_data %>% clean_names()
#create target note specific bog dataset
bog_notes <- bog_data %>%
  filter(!is.na(target_notes), str_trim(target_notes) != "") %>%
  mutate(decimal_latitude = lat_clean) %>%
  mutate(decimal_longitude = lon_clean) %>%
  mutate(occurrence_id = event_id_1) %>%
  mutate(target_notes = target_notes_2) %>%
  select(event_id, occurrence_id, habitat_type, 
         scientific_name, common_name, target_notes,
         decimal_latitude, decimal_longitude) %>%
  mutate(site = "South") %>%
  mutate(source = "bog")

#combine into one target notes layer
target_notes_layer <- bind_rows(veg_notes, bog_notes) %>%
  mutate(note_flag = "Has Target Note")

glimpse(target_notes_layer)

#write.csv(target_notes_layer, paste(outpath,"TargetNotes_Points.csv"))

#######################################################################################
####################   Then aggregate target notes by polygon #########################
#######################################################################################
library(sf)

# load in phase 1 polygons
habitat_polygons <- st_read("C:/Users/Ross Noble/CodeDirectories/UofE_PSEE_EcoImpactAssessment/Data/Spatial_Sites/Phase_1_Habitat/Phase1_Habitat_Polygons.shp")

#make polygon geometries valid
habitat_polygons <- habitat_polygons %>%  st_make_valid()

#convert target notes to spatial points and convert CRS to match habitat mapping
notes_sf_bng <- target_notes_layer %>%
  filter(!is.na(decimal_longitude), !is.na(decimal_latitude)) %>%
  st_as_sf(coords = c("decimal_longitude", "decimal_latitude"), crs = 4326) %>%
  st_transform(crs = 27700) #

#conduct a spatial join: Attach a polygon ID to each point
notes_joined <- st_join(notes_sf_bng,habitat_polygons, join = st_within)

# combine notes that fall in the same polygon
notes_combined <- notes_joined %>%
  mutate(
    x_coord = st_coordinates(.)[,1],
    y_coord = st_coordinates(.)[,2]
  ) %>%
  st_drop_geometry() %>%
  group_by(fid) %>%
  summarise(
    site = first(site),
    habitat_type = first(habitat_type),
    Phase1_cod = first(Phase1_cod),
    combined_notes = paste(unique(target_notes), collapse = " | "),
    note_count = n(),
    #take mean coordinate values as point location
    x_coord = mean(x_coord, na.rm = TRUE),
    y_coord = mean(y_coord, na.rm = TRUE)
  )

#check output
glimpse(notes_combined)

#convert combined notes back into spatial points
notes_combined_sf <- notes_combined %>%
  st_as_sf(coords = c("x_coord","y_coord"), crs = 27700) %>%
  mutate(polygon_fid = fid) %>%
  select(-fid) #drop fid layer so QGIS doesn't get confused

#check it looks right
plot(st_geometry(notes_combined_sf))

#define output path
outpath <- "C:/Users/Ross Noble/CodeDirectories/UofE_PSEE_EcoImpactAssessment/Data/Spatial_Sites/Phase_1_Habitat/"

#st_write(notes_combined_sf, file.path(outpath,"target_notes_combined.gpkg"),
         layer = "target_notes_combined", delete_layer = TRUE)
