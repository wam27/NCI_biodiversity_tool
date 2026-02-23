#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

######### BIODIVERSITY TOOL SPATIAL OVERLAPING WITH PROTECTED AREAS ############

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

#### READ ME ####

##THIS IS THE THIRD PART on a series of instances for the NCI Biodiversity Tool project.
#This tool will show biodiversity indicators within protected areas in the 
#Tropical Andes. We will get info on species richness, biodiversity indicators, 
#and threats.

### GOAL ###

#Estimate species richness in protected areas


# Load libraries
library(terra)   # Spatial vector/raster operations
library(dplyr)   # Data manipulation

#Set working directory
setwd("D:/Projects2026/NCI_2026/")

#Load functions
# Load R function that computes species–PA relationships
path_function <- "Scripts/Git/NCI_biodiversity_tool/base/complete_scripts/"
ranges_pa <- dget(file.path(path_function, "Ranges_in_PA_fun.R"))


# ~===========================================================================~
####------------------------ A. Input data --------------------------------####
# ~===========================================================================~

AOI1 <- vect("Data/CountryBoundaries/MCEPB.gpkg")                                    # Area of Interest (any polygon where richness needs to be estimated)                                    
AOI1 <- buffer(AOI1, width = 1000)                                                    # Buffer if required
AOI2 <- vect("Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp")
AOI3 <- vect("Data/Protected_Areas/Programas/Mosaicos/Mosaicos.shp")
AOI4 <- vect("Data/Protected_Areas/Programas/Supermosaicos/Supermosaicos.shp")

gadm_ecu <- gadm("Colombia", level = 0, path = "CountryBoundaries/")
AOI1 <- buffer(gadm_ecu, width = 1000)

#BIRDS
ranges1 <- vect(
  "Data/Ranges/BIRDS_HBW_Birdlife/species/BOTW_2025.gpkg", layer = "all_species"    # Species ranges
)

#AMPHIBIANS
AMPH_IUCN_Ranges1 <- vect("Data/Ranges/AMPHIBIANS_IUCN/AMPHIBIANS_PART1.shp")
AMPH_IUCN_Ranges2 <- vect("Data/Ranges/AMPHIBIANS_IUCN/AMPHIBIANS_PART2.shp")

ranges2 <- rbind(AMPH_IUCN_Ranges1,AMPH_IUCN_Ranges2)

#MAMMALS
Global_Ranges1 <- vect("Data/Ranges/MAMMALS_IUCN/MAMMALS_PART1.shp")
Global_Ranges2 <- vect("Data/Ranges/MAMMALS_IUCN/MAMMALS_PART2.shp")

ranges3 <- rbind(Global_Ranges1,Global_Ranges2)

#REPTILES
REPT_IUCN_Ranges1 <- vect("Data/Ranges/REPTILES_IUCN/REPTILES_PART1.shp")
REPT_IUCN_Ranges2 <- vect("Data/Ranges/REPTILES_IUCN/REPTILES_PART2.shp")

ranges4 <- rbind(REPT_IUCN_Ranges1,REPT_IUCN_Ranges2)

#Get species column
spp_name <- ranges1$sci_name                                                          # Use - names(ranges) - to know the column name for species

                                                                                     # Defensive check: species names must exist: stopifnot(!is.null(spp_name))
# ~===========================================================================~
####------------------------ B. Run species–conservation area analysis ----####
# ~===========================================================================~

# Running function
r_pa <- ranges_pa(ranges1, spp_name, AOI4)                                            


# Extract outputs
n_spp     <- r_pa[[1]]                                                              # Total species richness across all CAs
spp_in_aoi <- r_pa[[2]]                                                             # Species-by-CA table with richness
ranges_in_aoi <- r_pa[[3]]                                                          # ranges overlapping AOI  


write.csv(spp_in_aoi, "Data/Ranges/REPTILES_IUCN/output_ranges/IUCN_MCEPB_1804.csv", fileEncoding = "latin1")
writeVector(ranges_in_aoi, "Data/Ranges/REPTILES_IUCN/output_ranges/IUCN_MCEPB_1804.gpkg",overwrite = TRUE)


# ~===========================================================================~
####------------------------ C. Filter out ranges output ----####
# ~===========================================================================~

ranges_in_aoi_ENM<-ranges_in_aoi[ranges_in_aoi$presence == 1 &
                                   ranges_in_aoi$origin == 1 &
                                   ranges_in_aoi$seasonal <= 3]
ENM_spp_in_aoi <- values(ranges_in_aoi_ENM)

n_spp2<- length(unique(ranges_in_aoi_ENM$sci_name))

write.csv(ENM_spp_in_aoi, "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/BOTW_ENM_Supermosaic_1399.csv")

ranges_in_aoi_else<-ranges_in_aoi[!(ranges_in_aoi$presence == 1 &
                                   ranges_in_aoi$origin == 1 &
                                   ranges_in_aoi$seasonal <= 3)]

n_spp3<- length(unique(ranges_in_aoi_else$sci_name))


# ~===========================================================================~
####------------------------ D. Add IUCN category information -------------####
# ~===========================================================================~

spp_list <- read.csv(
  "Transfer/Complete_lists/reptiles_comp_list/Reptiles_MCEPB_2117.csv",             #optional: Species list with IUCN categories
  fileEncoding = "latin1"
)

# Join IUCN categories by scientific name
spp_in_ca <- spp_in_ca %>%
  left_join(
    spp_list %>% 
      select(sci_name, category),
    by = "sci_name"
  ) %>%
  rename(IUCN_cat = category)

# ~===========================================================================~
####------------------------ E. Optional checks ---------------------------####
# ~===========================================================================~

# How many species lack IUCN information?
sum(is.na(spp_in_ca$IUCN_cat))

# Quick overview of categories represented
table(spp_in_ca$IUCN_cat, useNA = "ifany")

