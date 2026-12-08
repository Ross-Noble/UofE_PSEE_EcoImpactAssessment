library(tidyverse)
library(janitor)
library(lubridate)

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
