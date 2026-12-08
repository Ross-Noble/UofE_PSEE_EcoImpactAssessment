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

#make into one dataframe
all_species <- bind_rows(north_clean, south_clean)

#export optional
#write.csv(all_species, "C:/Users/Ross Noble/CodeDirectories/UofE_PSEE_EcoImpactAssessment/Data/Species_Records/Raw Data/Occurrence_Data/Species_Occurence_records_NBNA_all.csv")

# now prepare the species names for consistency
all_species_clean <- all_species %>%
  mutate(scientific_name_clean = str_trim(str_to_lower(scientific_name)))

#load in the lookup references
sbl_clean <-read.csv("C:/Users/Ross Noble/CodeDirectories/UofE_PSEE_EcoImpactAssessment/Data/Species_Records/Processed_Data/sbl_priority.csv")
griis_clean <- read.csv("C:/Users/Ross Noble/CodeDirectories/UofE_PSEE_EcoImpactAssessment/Data/Species_Records/Processed_Data/nnss_invasive.csv")
protected_clean <- read_csv(
  "C:/Users/Ross Noble/CodeDirectories/UofE_PSEE_EcoImpactAssessment/Data/Species_Records/Processed_Data/protected_species.csv",
  locale = locale(encoding = "Latin1") #encoding is necessary due to formatting issues
)
#prepare their names for consistency
sbl_clean <- sbl_clean %>%
  mutate(scientific_name_clean = str_trim(str_to_lower(scientific_name)))

griis_clean <- griis_clean %>%
  mutate(scientific_name_clean = str_trim(str_to_lower(scientific_name)))

protected_clean <- protected_clean %>%
  mutate(scientific_name_clean = str_trim(str_to_lower(current_taxon_name)))

screened <- all_species_clean %>%
  left_join(sbl_clean %>% select(scientific_name_clean, sbl_status = status),
            by = "scientific_name_clean") %>%
  left_join(griis_clean %>% select(scientific_name_clean, invasive_status = status),
            by = "scientific_name_clean") %>%
  left_join(protected_clean %>% select(scientific_name_clean, protected_status = status),
            by = "scientific_name_clean")

#add in rare endemics for consideration
rare_endemic_species <- c("sorbus arranensis", "sorbus pseudofennica") #Arran whitebeam and cut-leaved whitebeam

screened <- screened %>%
  mutate(rarity_endemism = if_else(scientific_name_clean %in% rare_endemic_species, "Y", "N"))

#now compile the list of "important species"
important_species <- screened %>%
  filter(!is.na(sbl_status) | !is.na(protected_status) | !is.na(invasive_status) | rarity_endemism == "Y") %>%
  select(site, scientific_name,common_name,sbl_status,protected_status,invasive_status,rarity_endemism)

outpath <- "C:/Users/Ross Noble/CodeDirectories/UofE_PSEE_EcoImpactAssessment/Data/Species_Records/Processed_Data/"

#write.csv(important_species, file = paste(outpath,"Important_Species_Recorded_.csv"))
