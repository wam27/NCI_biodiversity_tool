#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

#########################  BIODIVERSITY TOOL  #################################

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


#THIS IS THE FIRST PART on a series of instances for the NCI Biodiversity Tool project.
#This tool will show biodiversity indicators within protected areas in the 
#Tropical Andes. We will get info on species richness, biodiversity indicators, 
#and threats.


#...............................................................................
#................... BIRDS  ....................................................
#...............................................................................


#GOAL

#For birds, the best information on ranges come from HBW and Birdlife.
#We follow HBW taxonomy to get country level ranges. We got HBW species list from
#Avibase.

#MAIN METHOD
#>>>>>>>>>
#HBW-Birdlife
#Taxonomy must consider Avilist and Official lists


############# A. GET SPECIES RANGES #############


#install.packages(c("sf", "tidyverse", "terra"))
#install.packages("tictoc")#for tracking process time
#install.packages("sp")

# Load packages
library(tidyverse) # For data manipulation
library(terra)     # Alternative for raster/vector processing
library(tictoc)
library(sp)
library(geodata)

# Set up the environment
setwd("D:/Projects2026/NCI_2026/")

# 1. Get global ranges
global_gpkg_path <- "Data/Ranges/BIRDS_HBW_Birdlife/species/BOTW_2025.gpkg"
Global_Ranges <- vect(global_gpkg_path, layer = "all_species")

# 2. Get countries limits
country_limits <- vect("Data/CountryBoundaries/MCEPB_diss.gpkg")
country_limits_buff <- buffer(country_limits, width = 1000)

#________________________________________________________
#############  C. MATCH WITH COUNTRY LIMITS #############
#________________________________________________________

match_spp <- relate(Global_Ranges, country_limits_buff, relation="intersects")
match_spp2 <- Global_Ranges[match_spp]                                                    #4700 ranges

print(length(unique(match_spp2$sci_name)))                                                #3473 spp

writeVector(match_spp2, paste0(
  "Data/Ranges/BIRDS_HBW_Birdlife/species/HBW_SPAT_MCEPB_3473.gpkg"), overwrite=TRUE)


#Filter Extant, Native, and Migratory species only
HBW_ALL_ENM <- match_spp2[match_spp2$presence == 1 &
                            match_spp2$origin == 1 &
                            match_spp2$seasonal <= 3]

writeVector(HBW_ALL_ENM, 
            "Data/Ranges/BIRDS_HBW_Birdlife/species/HBW_SPAT_MCEPB_ENM_3441.gpkg", 
            overwrite=TRUE)                                                                #3441 species    

#Filter anything else
HBW_ALL_else<-match_spp2[!(match_spp2$presence == 1 &
                             match_spp2$origin == 1 &
                             match_spp2$seasonal <= 3)]                                         

writeVector(HBW_ALL_else, 
            "Data/Ranges/BIRDS_HBW_Birdlife/species/HBW_SPAT_MCEPB_else_494.gpkg", 
            overwrite=TRUE)                                                                #494 species


