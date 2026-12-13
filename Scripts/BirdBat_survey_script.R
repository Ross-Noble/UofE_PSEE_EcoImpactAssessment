rm(list=ls())

library(tidyverse)
library(janitor)

bb_occ <- read.csv("C:/Users/Ross Noble/CodeDirectories/UofE_PSEE_EcoImpactAssessment/Data/Survey_Data/BirdBat/Bird_bat_Associated_Occurrences.csv") %>%
  clean_names()

# remove blank rows, repeated header rows embedded in the data, and placeholder NA rows
bb <- bb_occ %>%
  filter(
    !is.na(event_id), 
    event_id != "eventID",                  
    !str_detect(scientific_name, "^N/?A$"),
    occurrence_status == 1
  )

# parse site, method and taxon group #AI assisted
bb_parsed <- bb %>%
  mutate(
    site = case_when(
      str_starts(event_id, "NS") ~ "North",
      str_starts(event_id, "SS") ~ "South",
      TRUE ~ NA_character_
    ),
    method = case_when(
      str_detect(event_id, "-PC-")   ~ "Point Count",
      str_detect(event_id, "-AUBA-") ~ "Acoustic (AudioMoth - Bat)",
      str_detect(event_id, "-AUBI-") ~ "Acoustic (AudioMoth - Bird)",
      TRUE ~ NA_character_
    ),
    taxon_group = case_when(
      class == "Aves" ~ "Bird",
      class == "Mammalia" ~ "Bat",
      TRUE ~ NA_character_
    ),
    detection_type = if_else(method == "Point Count", "Point Count", "Acoustic")
  )

#fix species naming that's incorrect
bb_parsed <- bb_parsed %>%
  mutate(scientific_name = str_squish(scientific_name))

#create lookup table #AI assisted
name_corrections <- c(
  "Fringillia coelebs"        = "Fringilla coelebs",
  "Fingilla coelebs"          = "Fringilla coelebs",
  "Fingillia coelebs"         = "Fringilla coelebs",
  "Periparus ater"            = "Periparus ater",
  "Tachybatus ruficollis"     = "Tachybaptus ruficollis",
  "Certhia familaris"         = "Certhia familiaris",
  "Corvus monedula"           = "Coloeus monedula",
  "Corvus modedula"           = "Coloeus monedula",
  "Plectous auritus"          = "Plecotus auritus",
  "Plectos auritus"           = "Plecotus auritus",
  "Plecotus auritus "         = "Plecotus auritus",
  "Plectous austriacus"       = "Plecotus austriacus",
  "Pleoctus austriacus"       = "Plecotus austriacus",
  "Myotis natterei"           = "Myotis nattereri",
  "Pipistellus pipistrellus"  = "Pipistrellus pipistrellus",
  "Phyloscopus inornatus"     = "Phylloscopus inornatus",
  "Turdus illiacus"           = "Turdus iliacus",
  "Corvus corone/corvus cornix" = "Corvus corone/cornix (unidentified)"
)

#change the names
bb_parsed <- bb_parsed %>%
  mutate(scientific_name = recode(scientific_name, !!!name_corrections))

#check names
bb_parsed %>%
  distinct(scientific_name) %>%
  arrange(scientific_name) %>%
  print()

# assess species richness
richness_summary <- bb_parsed %>%
  filter(!is.na(taxon_group)) %>%
  group_by(site, taxon_group, detection_type) %>%
  summarise(species_richness = n_distinct(scientific_name), .groups = "drop")

print(richness_summary)


#create a presence data table stratified by site
presence_table <- bb_parsed %>%
  filter(!is.na(taxon_group)) %>%
  distinct(scientific_name, taxon_group, site, detection_type) %>%
  mutate(present = "1") %>%
  pivot_wider(
    names_from = c(site, detection_type),
    values_from = present,
    values_fill = ""
  ) %>%
  arrange(taxon_group, scientific_name)

print(presence_table)

#write.csv(presence_table,"C:/Users/Ross Noble/CodeDirectories/UofE_PSEE_EcoImpactAssessment/Data/Survey_Data/BirdBat/processed/birdbat_presence_summary_.csv")

#now create a species richness figure stratified by site and survey method
ggplot(richness_summary, aes(x = detection_type, y = species_richness, fill = site)) +
  geom_col(position = "dodge") +
  geom_text(aes(label = species_richness), position = position_dodge(width = 0.9), vjust = -0.4) +
  facet_wrap(~ taxon_group, scales = "free_x") +
  scale_fill_manual(values = c("North" = "#2c3e50", "South" = "#7f8c8d")) +
  labs(
    title = "Species Richness by Detection Method and Site",
    x = "Detection Method",
    y = "Number of Species Detected",
    fill = "Site"
  ) +
  ylim(0,35) +
  theme_minimal() 
