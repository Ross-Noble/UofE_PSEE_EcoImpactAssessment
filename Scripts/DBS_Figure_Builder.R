library(ggplot2)
library(tidyverse)
library(janitor)
library(patchwork)

#load in the important species from the deskbased search
DBS_imp_species <- read.csv("C:/Users/Ross Noble/CodeDirectories/UofE_PSEE_EcoImpactAssessment/Data/Species_Records/Processed_Data/Important_Species_Recorded.csv")

########### now prep for plotting #################

#transform the data into long format, excluding rarity/endemism bc it's only one datapoint
DBS_imp_species_long <- DBS_imp_species %>%
  pivot_longer(
    cols = c(sbl_status, protected_status, invasive_status),
    names_to = "Status_Type",
    values_to = "Status_Value"
  )

#filter any obs with no important status and rename for clarity
DBS_imp_species_long <- DBS_imp_species_long %>%
  filter(!is.na(Status_Value)) %>%
  mutate(
    Status_Type = recode(Status_Type,
                         sbl_status = "Priority Species (SBL)", 
                         protected_status = "Protected Species", 
                         invasive_status = "Invasive Species"
                         )
  )

dbs_IS1 <- ggplot(DBS_imp_species_long, aes(x = site, fill = Status_Value)) +
  geom_bar(position = "dodge") +
  scale_fill_manual(values = c(
    "Scottish Biodiversity List - Priority Species" = "#E69F00",
    "GRIIS GB - Introduced/Invasive Species" = "#FF0800",
    "Protected Species List - Scotland" = "#2E6F40"
  )) +
  labs(
    title = "Number of Species of Conservation Concern by Site",
    x = "Site",
    y = "Number of Species",
    fill = "Status Category"
  )+
  theme_minimal()+
  theme(legend.position = "bottom")
dbs_IS1

#ggsave

#load in General Occurrence data from desk_based search
DBS_species <- read.csv("C:/Users/Ross Noble/CodeDirectories/UofE_PSEE_EcoImpactAssessment/Data/Species_Records/Raw Data/Occurrence_Data/Species_Occurence_records_NBNA_all.csv") %>%
  clean_names()

glimpse(DBS_species)

# lets plot overall recorded site richness
richness <- DBS_species %>%
  group_by(site) %>%
  summarise(n_species = n_distinct(scientific_name))

dbs_s1 <- ggplot(richness, aes(x = site, y = n_species, fill = site)) +
  geom_col(width = 0.5)+
  geom_text(aes(label = n_species), vjust = -0.5, size = 5)+
  scale_fill_manual(values = c("North" = "#2c3e50", "South" = "#7f8c8d")) +
  labs(
    title = "Total Species Richness Recorded by Site",
    x = "Site",
    y = "Number of Species Recorded"
  ) +
  coord_cartesian(ylim = c(0, 450))+
  theme_minimal()+
  theme(legend.position = "none")
dbs_s1

#now lets plot species by site and overlap
species_by_site <- DBS_species %>%
  distinct(scientific_name, site) %>%
  group_by(scientific_name) %>%
  summarise(sites_found = paste(sort(unique(site)), collapse = " & "))

overlap_summary <- species_by_site %>%
  mutate(category = case_when(
    sites_found == "North" ~ "North only",
    sites_found == "South" ~ "South only",
    sites_found == "North & South" ~ "Both sites"
  )) %>%
  count(category)

dbs_s2 <- ggplot(overlap_summary, aes(x = category, y = n, fill = category)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = n), vjust = -0.5, size = 5) +
  scale_fill_manual(values = c(
    "North only" = "#7fcdbb",
    "South only" = "#edf8b1",
    "Both sites" = "#2c7fb8"
  )) +
  labs(
    title = "Species Overlap Between Sites",
    x = NULL,
    y = "Number of Species Recorded"
  ) +
  coord_cartesian(ylim = c(0, 225)) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "none")

#plot in one figure
dbs_s1 + dbs_s2

DBS_imp_species_long[DBS_imp_species_long$Status_Type == "Invasive Species",]
