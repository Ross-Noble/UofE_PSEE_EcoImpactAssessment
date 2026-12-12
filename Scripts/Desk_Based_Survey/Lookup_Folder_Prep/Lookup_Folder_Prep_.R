library(tidyverse)
library(janitor) #allows use of clean_names()
library(fuzzyjoin) # if names don't match exactly

#load in reference lookups
base_path <- "C:/Users/Ross Noble/CodeDirectories/UofE_PSEE_EcoImpactAssessment/Data/Species_Records/Raw Data"

sbl_path <- file.path(base_path, "Scottish_Biodiversity_List_revised_2025.csv")
griis_path <- file.path(base_path, "Global_Register_of_Introduced_and_Invasive_Species_-_Great_Britain.csv")
protected_path <- file.path(base_path, "Protected species list - occurs in Scotland (A3271735).csv")

sbl_raw <- read_csv(sbl_path) %>% clean_names()
griis_raw <- read_csv(griis_path) %>% clean_names()
protected_raw <- read_csv(protected_path) %>% clean_names()

#inspect datasets
glimpse(sbl_raw)
glimpse(griis_raw)
glimpse(protected_raw)

processed_path <- "C:/Users/Ross Noble/CodeDirectories/UofE_PSEE_EcoImpactAssessment/Data/Species_Records/Processed_Data"
# --- Scottish Biodiversity List ---
sbl_clean <- sbl_raw %>%
  select(scientific_name) %>%          # add common_name here too if useful for matching
  distinct(scientific_name, .keep_all = TRUE) %>%
  mutate(status = "Scottish Biodiversity List - Priority Species")

#write_csv(sbl_clean, file.path(processed_path, "..", "sbl_priority.csv"))

# --- GRIIS Great Britain (invasive species) ---
griis_clean <- griis_raw %>%
  select(scientific_name) %>%
  distinct(scientific_name, .keep_all = TRUE) %>%
  mutate(status = "GRIIS GB - Introduced/Invasive Species")

#write_csv(griis_clean, file.path(processed_path, "..", "nnss_invasive.csv"))

# --- Protected Species List (Scotland) ---
protected_clean <- protected_raw %>%
  select(current_taxon_name) %>%
  distinct(current_taxon_name, .keep_all = TRUE) %>%
  mutate(status = "Protected Species List - Scotland")

#write_csv(protected_clean, file.path(processed_path, "..", "protected_species.csv"))
