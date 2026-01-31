#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

#########################  BIODIVERSITY TOOL REPTILES #######################

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

#This tool will show biodiversity indicators within protected areas in the 
#Tropical Andes. We will get info on species richness, biodiversity indicators, 
#and threats.

#GOAL
#>>>>>>>>>
#For reptiles we have two sources for ranges: IUCN and GARD and one single world 
#database: The Reptile Database. We preferred GARD as it seems to be more updated.
#The Reptile Database does not provide enough match with species ranges. Therefore,
#We performed a spatial overlapping for every country, which results in the highest number 
#of species. For each country I buffer boundaries to 5 km.

#MAIN METHOD
#>>>>>>>>>
#Spatial overlap between GARD ranges and country boundaries
#Taxonomy is based on The Reptile Database. There are NO official lists, except Mexico.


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

# 1. Get global ranges from GARD
REPT_GARD_Ranges <- vect(paste0(data_wd, "/Ranges/REPTILES_GARD1.7/Gard_1_7_ranges.shp"))
#REPT_GARD_Ranges$sci_name2 <- substr(REPT_GARD_Ranges$binomial, 1, nchar(REPT_GARD_Ranges$binomial) - 3)
# 2. Get global ranges from IUCN
REPT_IUCN_Ranges1 <- vect("Data/Ranges/REPTILES_IUCN/REPTILES_PART1.shp")
REPT_IUCN_Ranges2 <- vect("Data/Ranges/REPTILES_IUCN/REPTILES_PART2.shp")

REPT_IUCN_Ranges_Total <- rbind(REPT_IUCN_Ranges1,REPT_IUCN_Ranges2)
REPT_IUCN_Ranges_Total_df<-values(REPT_IUCN_Ranges_Total)

  

#############  B. READ THE REPTILE DATABASE LISTS #############

RD_CO<-read.csv(paste0(data_wd, "/Lists/List of Reptiles/The Reptile Database/RD_Colombia.csv"), encoding = "utf-8") # 660
RD_EC<-read.csv(paste0(data_wd, "/Lists/List of Reptiles/The Reptile Database/RD_Ecuador.csv"), encoding = "utf-8")  # 501
RD_PE<-read.csv(paste0(data_wd, "/Lists/List of Reptiles/The Reptile Database/RD_Peru.csv"), encoding = "utf-8")     # 552
RD_BO<-read.csv(paste0(data_wd, "/Lists/List of Reptiles/The Reptile Database/RD_Bolivia.csv"), encoding = "utf-8")  #  343
RD_ME<-read.csv(paste0(data_wd, "/Lists/List of Reptiles/The Reptile Database/RD_Mexico.csv"), encoding = "utf-8")   # 1031

#############  C. GADM BOUNDARIES #############

# Download GADM boundaries for Colombia (level 0 = country)
gadm_col <- gadm("Colombia", level = 0, path = "CountryBoundaries/")
Gorgona <- vect(paste0(data_wd, "/CountryBoundaries/Gorgona/WDPA_WDOECM_Nov2025_Public_10754_shp-polygons.shp"))
gadm_col2<- rbind(gadm_col,Gorgona)
gadm_col2 <- aggregate(gadm_col2, dissolve = TRUE)
gadm_col2 <- buffer(gadm_col2, width = 1000)

gadm_ecu <- gadm("Ecuador", level = 0, path = "CountryBoundaries/")
gadm_ecu <- buffer(gadm_ecu, width = 1000)
gadm_per <- gadm("Peru", level = 0, path = "CountryBoundaries/")
gadm_per <- buffer(gadm_per, width = 1000)
gadm_bol <- gadm("Bolivia", level = 0, path = "CountryBoundaries/")
gadm_bol <- buffer(gadm_bol, width = 1000)
gadm_mex <- gadm("Mexico", level = 0, path = "CountryBoundaries/")
gadm_mex <- buffer(gadm_mex, width = 1000)

all_countries<- rbind(gadm_col2,
                      gadm_ecu,
                      gadm_per,
                      gadm_bol,
                      gadm_mex)

all_countries <- aggregate(all_countries, dissolve = TRUE)

# 1. Filter polygons that intersect with AOI
Ranges_in_AOI <- relate(REPT_GARD_Ranges, all_countries, relation="intersects")

# 2. Get overlapping ranges
Ranges_in_AOI2 <- REPT_GARD_Ranges[Ranges_in_AOI]  


#Colombia  GARD-RD 561 //  IUCN-RD  539  //  GARD-spatial  633
#Ecuador   GARD-RD 431 //  IUCN-RD  405  //  GARD-spatial  495
#Peru      GARD-RD 461 //  IUCN-RD  425  //  GARD-spatial  503
#Bolivia   GARD-RD 301 //  IUCN-RD  293  //  GARD-spatial  371
#Mexico    GARD-RD 912 //  IUCN-RD  771  //  GARD-spatial  947
#ALL                                     //  GARD-spatial 2117


writeVector(Ranges_in_AOI2, paste0(data_wd,"/Ranges/REPTILES_GARD1.7/GARD_spatial_ALL.gpkg"), overwrite=TRUE)

#Add ecological data



