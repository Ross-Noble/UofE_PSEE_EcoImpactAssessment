rm(list=ls())
library(tidyverse)
library(janitor)
library(lubridate)

#load in the mammal data
cam <- read.csv("C:/Users/Ross Noble/CodeDirectories/UofE_PSEE_EcoImpactAssessment/Data/Survey_Data/Mammal/event_ipt_MamGroup_Occurences.csv") %>%
  clean_names()

#check the file
glimpse(cam)

#parse out site, clarify species name, and construct datetime
cam_parsed <- cam %>%
  mutate(
    site = case_when(
      str_starts(event_id, "NS") ~ "North",
      str_starts(event_id, "SS") ~ "South",
      TRUE ~ NA_character_
    ),
    scientific_name = str_squish(scientific_name),
    common_name = str_squish(common_name),
    # combine date + time into a proper datetime (dataset uses DD/MM/YY)
    datetime = dmy_hms(paste(event_date, occurence_time_stamp))
  )

#check for failures
cam_parsed %>% filter(is.na(datetime)) %>% select(event_id, event_date, occurence_time_stamp)

#use 30 minute rule to collapse multiple photos of same species in 30 minute window into detection events
independent_events <- cam_parsed %>%
  arrange(event_id, scientific_name, datetime) %>%
  group_by(event_id, scientific_name) %>%
  mutate(
    time_gap_mins = as.numeric(difftime(datetime, lag(datetime), units = "mins")),
    new_event = is.na(time_gap_mins) | time_gap_mins > 30
  ) %>%
  mutate(independent_event_id = cumsum(new_event)) %>%
  ungroup()

#now collapse each row into an independent event
events_summary <- independent_events %>%
  group_by(site, event_id, scientific_name, common_name, independent_event_id) %>%
  summarise(
    n_photos = n(),
    max_count = max(quantity_individuals, na.rm = TRUE),
    first_detection = min(datetime),
    habitat_type = first(habitat_type),
    .groups = "drop"
  )

#organize species detections by camera location and site
species_by_site <- events_summary %>%
  group_by(site, common_name, scientific_name) %>%
  summarise(
    independent_detections = n(),
    total_individuals_w_repeats = sum(max_count),
    .groups = "drop"
  ) %>%
  arrange(site, desc(independent_detections))

print(species_by_site)

#write.csv(species_by_site,"C:/Users/Ross Noble/CodeDirectories/UofE_PSEE_EcoImpactAssessment/Data/Survey_Data/Mammal/processed/mammal_detections_bysite.csv")

#now make a bar plot of detection events and stratify by species and site
ggplot(species_by_site, aes(x = reorder(common_name, independent_detections), 
                            y = independent_detections, fill = site)) +
  geom_col(position = "dodge") +
  scale_fill_manual(values = c("North" = "#2c3e50", "South" = "#7f8c8d")) +
  labs(
    title = "Independent Camera Trap Detections by Species and Site",
    x = "Species",
    y = "Number of Independent Detection Events",
    fill = "Site"
  ) +
  theme_minimal(base_size = 13)
