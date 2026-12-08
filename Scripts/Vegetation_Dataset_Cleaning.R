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
