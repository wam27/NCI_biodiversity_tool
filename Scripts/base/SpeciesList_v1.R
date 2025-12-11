###############################################################################
###############################################################################

#########################  BIODIVERSITY TOOL  #################################


#This tool will show biodiversity indicators within protected areas in the 
#Tropical Andes. We will get info on species richness, biodiversity indicators, 
#and threats.

#GOAL
#In the first part, we will develop a protocol to get a species list for each of
#the Protected Areas. 
#We will get country limits for five countries where NC works: Mexico, Colombia
#Ecuador, Peru, and Bolivia. All together are defined as the Area of Interest or AOI.



# Set up the environment
data_wd<-setwd("D:/Projects2026/NCI_2026/Data")
#getwd()  # Check current directory


#############  A. READ COUNTRY BOUNDARIES #############


#install.packages("geodata")

# Load packages
library(geodata)
library(dplyr)   
library(sf)        # For reading geospatial data (recommended)

# 1. Download GADM boundaries for Colombia (level 0 = country)
gadm_mex <- gadm("Mexico", level = 0, path = "CountryBoundaries/")
gadm_col <- gadm("Colombia", level = 0, path = "CountryBoundaries/")
gadm_ecu <- gadm("Ecuador", level = 0, path = "CountryBoundaries/")
gadm_per <- gadm("Peru", level = 0, path = "CountryBoundaries/")
gadm_bol <- gadm("Bolivia", level = 0, path = "CountryBoundaries/")

gadm_all <- rbind(gadm_mex, gadm_col, gadm_ecu, gadm_per, gadm_bol) #put all countries together


# 3. Save to file
#writeVector(gadm_cepb_merged, paste0(data_wd,"/CountryBoundaries/MCEPB.gpkg"), overwrite=TRUE)


############# B. GET SPECIES RANGES #############


#install.packages(c("sf", "tidyverse", "terra"))
#install.packages("tictoc")#for tracking process time
#install.packages("sp")

# Load packages
library(tidyverse) # For data manipulation
library(terra)     # Alternative for raster/vector processing
library(tictoc)
library(sp)


# 1. Path to geospatial file
gpkg_path <- paste0(data_wd, "/Ranges/BIRDS_HBW_Birdlife/species/BOTW_2025.gpkg")

# 2. Read layers
Ranges <- vect(gpkg_path, layer = "all_species")


# 4. Save to file
#writeVector(Ranges_NB, paste0(data_wd,"/Ranges/BIRDS_HBW_Birdlife/species/ranges_in_AOI.gpkg"), overwrite=TRUE)


############# C. OVERLAY POLYGONS #############

BioData<- data.frame(id = integer(), 
                     taxa = character(), 
                     species = numeric(),
                     co= character())

Ranges_list<-list()
taxa<- "Aves"

for  (a in 1:length(gadm_all)){
 
  country<- gadm_all$COUNTRY[a]
  aoi<- gadm_all[a]
  
  tic(country)
  
  # 1. Filter polygons that intersect with AOI
  Ranges_in_AOI <- relate(Ranges, aoi, relation="intersects")
  
  # 2. Get overlapping ranges
  Ranges_in_AOI2 <- Ranges[Ranges_in_AOI]  
  
  # 3. Remove duplicates
  Ranges_in_AOI_merged<- aggregate(
    Ranges_in_AOI2,                            
    by="sci_name",
    fun= "first"
  )
  
  Ranges_in_AOI_merged$taxa <- taxa
  Ranges_in_AOI_merged$co <- country

  
  Ranges_list[[a]] <-  Ranges_in_AOI_merged
  
  temp <- data.frame(id = a, 
                     taxa= taxa,
                     species = nrow(Ranges_in_AOI_merged), 
                     co = country,
                     time=toc())
  
  BioData<- rbind(BioData, temp)
 
}

Ranges_all <- do.call(rbind, Ranges_list)



# 4. Save to file
writeVector(Ranges_all, paste0(data_wd,"/Ranges/BIRDS_HBW_Birdlife/species/ranges_by_AOI.gpkg"), 
            overwrite=TRUE)

nrow(Ranges_all)
