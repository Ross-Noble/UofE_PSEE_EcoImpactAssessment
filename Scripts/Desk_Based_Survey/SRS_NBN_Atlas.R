library(tidyverse)
library(janitor) #allows use of clean_names()
library(fuzzyjoin) # if names don't match exactly

# Read in both NBN exports
north <- read.csv("C:/Users/Ross Noble/UofE EIA Files/Species_Records/North_Hill/Species_Occurence_records_NBNA_North.csv") %>% clean_names()
south <- read.csv("C:/Users/Ross Noble/UofE EIA Files/Species_Records/South_Hill/Species_Occurence_records_NBNA_South.csv") %>% clean_names()

north$site <- "North"
south$site <- "South"

#check if column names are duplicated
names(north)[duplicated(names(north)) | duplicated(names(north), fromLast = TRUE)] #duplicated name, output = TRUE
names(south)[duplicated(names(south)) | duplicated(names(south), fromLast = TRUE)] #duplicated name, output = TRUE

#now build a clean master species list per site
unique(north$taxon_rank) #see taxon ranks in dataset to inform filtration

north_clean <- north %>%
  select(scientific_name, common_name, taxon_rank, site) %>%
  # filter(taxon_rank == c("species")) %>%   #subset to species if warranted
  distinct(scientific_name, .keep_all = TRUE)

south_clean <- south %>%
  select(scientific_name, common_name, taxon_rank, site) %>%
  # filter(taxon_rank == c("species")) %>%   
  distinct(scientific_name, .keep_all = TRUE)

all_species <- bind_rows(north_clean, south_clean)
