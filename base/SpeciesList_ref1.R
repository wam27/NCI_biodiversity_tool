#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

#########################  BIODIVERSITY TOOL  #################################

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

#### READ ME ####

#This tool will show biodiversity indicators within protected areas in the 
#Tropical Andes. We will get info on species richness, biodiversity indicators, 
#and threats.

#In this section I am attempting to overlap country boundaries with species ranges 
#to get number of specie per country. 

#The first step is to call country boundaries via GADM 
#Then, I merged all boundaries into one single polygon.

#Second, I get bird ranges from Birdlife. Here, I downloaded all ranges via web query.
#Then, I filter for only a subset of species with native and breeding. 
#So this excludes everything else.

#I try to fix some geometries from birdlife ranges but had no success.
#The workaround solution was to use Terra package.
#The overlapping analysis shows 2823 native and breeding birds species across 
#four countries.

#This code is deprecated (no longer active), so I will use it only for reference.



# Set up the environment
data_wd<-setwd("D:/Projects2026/NCI_2026/Data")
#getwd()  # Check current directory


#############  A. READ COUNTRY BOUNDARIES #############


#install.packages("geodata")
library(geodata)
library(dplyr)   
library(sf) 

# Download GADM boundaries for Colombia (level 0 = country)
gadm_col <- gadm("Colombia", level = 0, path = "CountryBoundaries/")
gadm_ecu <- gadm("Ecuador", level = 0, path = "CountryBoundaries/")
gadm_per <- gadm("Peru", level = 0, path = "CountryBoundaries/")
gadm_bol <- gadm("Bolivia", level = 0, path = "CountryBoundaries/")


# Merge them into a single polygon
gadm_cepb <- rbind(gadm_col, gadm_ecu, gadm_per, gadm_bol) #put all countries together
gadm_cepb_merged <- aggregate(gadm_cepb, dissolve = TRUE)

# Convert to sf and save a copy
gadm_cepb_merged_sf <- st_as_sf(gadm_cepb_merged)
gadm_cepb_merged_sf_wgs84 <- st_transform(gadm_cepb_merged_sf, crs = 4326) #Reproject to WGS84
#st_write(gadm_cepb_merged_sf_wgs84, "CountryBoundaries/CEPB.gpkg")


############# B. GET SPECIES RANGES #############


#install.packages(c("sf", "tidyverse", "terra"))
#install.packages("tictoc")#for tracking process time
#install.packages("sp")

# Load packages
library(tidyverse) # For data manipulation
library(terra)     # Alternative for raster/vector processing
library(tictoc)
library(sp)


# Path to geospatial file
gpkg_path <- paste0(data_wd, "/Ranges/BIRDS_HBW_Birdlife/species/BOTW_2025.gpkg")

# List available layers
st_layers(gpkg_path)

#Read layers
Ranges <- st_read(gpkg_path, layer = "all_species")
Ranges_wgs84 <- st_transform(Ranges, crs = 4326) #Reproject to WGS84

#Select native and breeding species only. Save a copy. Number of geometries 12689
Ranges_NB <- Ranges_wgs84 %>% 
  filter(
    presence == 1,
    origin == 1,
    (seasonal == 1 | seasonal == 2)
  )

#st_write(Ranges_NB,  paste0(data_wd, "/Ranges/BIRDS_HBW_Birdlife/species/BOTW_NB_2025.gpkg"))


tic("Check invalid")
# Check geometry validity first
invalid_idx <- which(!st_is_valid(Ranges_NB))
toc()

length(invalid_idx)   # how many invalid?

tic("fix invalid")
Ranges_NB[invalid_idx, ] <- st_make_valid(Ranges_NB[invalid_idx, ])
toc()

Ranges_valid <- st_as_sf(Ranges_NB) # convert back to sf


#head(Ranges)

###All ranges are ready for spatial analysis


############# C. OVERLAY POLYGONS #############

# Detect invalid geometries
invalid <- !st_is_valid(Ranges_wgs84)
sum(invalid)


# 4. Filter polygons that intersect with Colombia
tic("remove non/overlapping")
Ranges_small <- crop(Ranges_NB, gadm_cepb_merged) 
toc()

tic("intersect exact")
Ranges_in_AOI <- intersect(Ranges_small, gadm_cepb_merged)
toc()
Ranges_in_AOI <- do.call(rbind, Ranges_in_AOI)   # Merge list into one SpatVector


Ranges_in_AOI2 <- st_as_sf(Ranges_in_AOI) #2823 ranges

tic("get overlapping ranges")
Ranges_in_AOI3<-  st_filter(Ranges_valid, gadm_cepb_merged_sf_wgs84)
toc()