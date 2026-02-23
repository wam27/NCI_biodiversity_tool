library(terra)
library(dplyr)
library(stringr)

# Set up the environment
setwd("D:/Projects2026/NCI_2026/")

#Harmonized species list from five countries
HBW_AVI_ALL <- read.csv("Data/Lists/List of Birds/HBW_AVILIST_MCEPB_3473.csv")


#Areas for all Extant, Native and Seasonal species
AREAS_ENM_ALL <- read.csv("Data/AOHs/Birds_ENM_AOH_analysis.csv")


#Load HBW-BL species list for MCEPB to get endemics
HBW_cckl_ALL<- read.csv("Data/Lists/List of Birds/HBW-Birdlife/HBW_MCEPB_3570.csv", fileEncoding = 'latin1')

HBW_ENM_ALL <- AREAS_ENM_ALL %>%
  left_join(HBW_AVI_ALL, by="sci_name") %>%
  left_join(HBW_cckl_ALL, by="sci_name")

# Quick overview of categories represented
IUCN_table_all <- data.frame(category=HBW_ENM_ALL$category)

sum(sum(IUCN_table_all$category=="CR") ,
    sum(IUCN_table_all$category=="EN"),
    sum(IUCN_table_all$category=="VU"))

rrestricted_all <- sum(HBW_ENM_ALL$Area_km2<=50000)

df_endemic_all <- HBW_ENM_ALL %>%
  filter(str_detect(Observations, regex("endemic", ignore_case = TRUE)))

AOH_ENM_ALL <- sum(HBW_ENM_ALL$intersects==TRUE)


#species list per AOI
spp_AOI <- read.csv("Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/BOTW_ENM_Supermosaic_1399.csv")
spp_AOI_unique <- spp_AOI%>%
  distinct(sci_name)

HBW_ENM_AOI <- spp_AOI_unique %>%
  left_join(AREAS_ENM_ALL, by="sci_name") %>%
  left_join(HBW_AVI_ALL, by="sci_name") %>%
  left_join(HBW_cckl_ALL, by="sci_name")

# Quick overview of categories represented
IUCN_table_aoi <- data.frame(category=HBW_ENM_AOI$category)

sum(sum(IUCN_table_aoi$category=="CR") ,
    sum(IUCN_table_aoi$category=="EN"),
    sum(IUCN_table_aoi$category=="VU"))

rrestricted_aoi <- sum(HBW_ENM_AOI$Area_km2<=50000)

df_endemic_aoi <- HBW_ENM_AOI %>%
  filter(str_detect(Observations, regex("endemic", ignore_case = TRUE)))

AOH_ENM_AOI <- sum(HBW_ENM_AOI$intersects==TRUE)

