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
