library(tidyverse)
library(janitor)

#load in invert data
filepath <- "C:/Users/Ross Noble/CodeDirectories/UofE_PSEE_EcoImpactAssessment/Data/Survey_Data/Inverts"

occ <- read.csv(file.path(filepath,"COMBINED INSECT DATA COPY(Associated Occurrences).csv")) %>%
  clean_names()
  
events <- read.csv(file.path(filepath,"COMBINED INSECT DATA COPY(Sampling Events).csv")) %>%
  clean_names()

# fill eventID column (only the first row of each group has it)
occ <- occ %>%
  mutate(event_id = na_if(event_id,"")) %>%
  fill(event_id, .direction = "down")

glimpse(occ)

#parse site, habitat, and method from event_id #AI assisted function
occ_parsed <- occ %>% mutate(
  site = case_when(
    str_starts(event_id, "NS") ~ "North",
    str_starts(event_id, "SS") ~ "South",
    TRUE ~ NA_character_
    ),
  method = case_when(
    str_detect(event_id, "-MT-") ~ "Moth Trap",
    str_detect(event_id, "-SN-") ~ "Sweep Net",
    TRUE ~ NA_character_
  ),
  habitat_code = str_extract(event_id, "(?<=-)[A-Za-z]+(?=[0-9]*$)"), 
  habitat_type = case_when(
    method == "Moth Trap" ~ "Moth Trap (nocturnal Lepidoptera)",
    habitat_code == "H"   ~ "Heath",
    habitat_code == "BG"  ~ "Bog",
    habitat_code == "W"   ~ "Woodland",
    habitat_code == "B"   ~ "Bracken",
    habitat_code == "AG"  ~ "Acid Grassland",
    habitat_code == "S"   ~ "Scrub",
    TRUE ~ NA_character_
    )
  )

glimpse(occ_parsed)
occ_parsed$habitat_code

#subset to sweep-net data and collect metrics
sweep_summary <- occ_parsed %>%
  filter(method == "Sweep Net", !is.na(habitat_type)) %>%
  group_by(site,habitat_type) %>%
  summarize(
    taxa_richness = n_distinct(scientific_name),
    total_abundance = sum(organism_quantity, na.rm = TRUE),
    .groups = "drop"
  )

print(sweep_summary)
