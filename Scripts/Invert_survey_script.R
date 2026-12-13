rm(list=ls())
library(tidyverse)
library(janitor)
library(patchwork)

#load in invert data
filepath <- "C:/Users/Ross Noble/CodeDirectories/UofE_PSEE_EcoImpactAssessment/Data/Survey_Data/Inverts/raw"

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

# write.csv(occ_parsed, file = "C:/Users/Ross Noble/CodeDirectories/UofE_PSEE_EcoImpactAssessment/Data/Survey_Data/Inverts/processed/invert_occurrences_cleaned.csv")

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

#visualize taxa richness by habitat split by site
TR_inv <- ggplot(sweep_summary, aes(x = habitat_type, y = taxa_richness, fill = site)) +
  geom_col(position = "dodge") +
  geom_text(aes(label = taxa_richness), position = position_dodge(width = 0.9), vjust = -0.4) +
  scale_fill_manual(values = c("North" = "#2c3e50", "South" = "#7f8c8d")) +
  labs(
    title = "Non-Aquatic Macroinvertebrate Taxa Richness",
    x = "Habitat Type",
    y = "Number of Taxa Recorded",
    fill = "Site"
  ) +
  theme_minimal(base_size = 13) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))

#visualize total abundance by habitat split by site
TA_inv <- ggplot(sweep_summary, aes(x = habitat_type, y = total_abundance, fill = site)) +
  geom_col(position = "dodge") +
  geom_text(aes(label = total_abundance), position = position_dodge(width = 0.9), vjust = -0.4) +
  scale_fill_manual(values = c("North" = "#2c3e50", "South" = "#7f8c8d")) +
  labs(
    title = "Non-Aquatic Macroinvertebrate Abundance",
    x = "Habitat Type",
    y = "Total Individuals Recorded",
    fill = "Site"
  ) +
  theme_minimal(base_size = 13) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))

TR_inv + TA_inv

#assess moth trap results separately
moth_summary <- occ_parsed %>%
  filter(method == "Moth Trap", !is.na(habitat_type)) %>%
  group_by(site) %>%
  summarize(
    taxa_richness = n_distinct(scientific_name),
    total_abundance = sum(organism_quantity, na.rm = TRUE)
  )

print(moth_summary)

### assess under standardized effort ### AI assisted code

# count number of unique sampling events per habitat/site using occ_parsed only
events_parsed <- occ_parsed %>%
  filter(method == "Sweep Net", !is.na(habitat_type)) %>%
  distinct(site, habitat_type, event_id) %>%
  count(site, habitat_type, name = "n_sampling_points")

sweep_summary_standardised <- sweep_summary %>%
  left_join(events_parsed, by = c("site", "habitat_type")) %>%
  mutate(
    richness_per_sample = round(taxa_richness / n_sampling_points, 2),
    abundance_per_sample = round(total_abundance / n_sampling_points, 2)
  )

glimpse(sweep_summary_standardised)
#write.csv(sweep_summary_standardised, "C:/Users/Ross Noble/CodeDirectories/UofE_PSEE_EcoImpactAssessment/Data/Survey_Data/Inverts/processed/invert_sweep_metrics.csv")

#then plot moth abundance
ggplot(moth_summary, aes(x = site, y = taxa_richness, fill = site)) +
  geom_col(width = 0.5) +
  geom_text(aes(label = taxa_richness), vjust = -0.5) +
  scale_fill_manual(values = c("North" = "#2c3e50", "South" = "#7f8c8d")) +
  labs(title = "Moth Trap Taxa Richness by Site", x = "Site", y = "Number of Taxa") +
  theme_minimal(base_size = 13) +
  ylim(0,30)+
  theme(legend.position = "none")
