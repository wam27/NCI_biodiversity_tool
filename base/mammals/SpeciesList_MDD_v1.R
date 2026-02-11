#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

#########################  BIODIVERSITY TOOL MAMMALS ##########################

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

#This tool will show biodiversity indicators within protected areas in the 
#Tropical Andes. We will get info on species richness, biodiversity indicators, 
#and threats.

#GOAL
#>>>>>>>>>
#For mammals, I originally relied on the Mammal Diversity Database both for ranges and for 
#taxonomic reference. We selected version 1.2 of the MDD since it matches most 
#of the taxonomy for MDD ranges.

#Update
#After realizing that a spatial overlap between MDD ranges and country boundaries
#results in more species, I decided to go for this option

#MAIN METHODS
#>>>>>>>>>
#MDD Global ranges match with MDD v1.2 database
#MDD Global ranges overlap with country boundaries
#Taxonomy follows v1.2 and 2.3 of MDD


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

# 1. Get global ranges from IUCN
Global_Ranges1 <- vect("Data/Ranges/MAMMALS_IUCN/MAMMALS_PART1.shp")
Global_Ranges2 <- vect("Data/Ranges/MAMMALS_IUCN/MAMMALS_PART2.shp")

Global_Ranges_Total <- rbind(Global_Ranges1,Global_Ranges2)
Global_Ranges_Total_df<- values(Global_Ranges_Total)

# 2. Get global ranges from MDD

MDD_Global_Ranges <- vect("Data/Ranges/MAMMALS_MDD/MDD_Global.gpkg") #6360 Harmonized to MDD v1.2


# 3. iNaturalist ranges
iNat_Ranges <- vect(paste0(data_wd,"/Ranges/MAMMALS_iNaturalist/iNaturalist_geomodel_Mammalia.gpkg")) #6360 Harmonized to MDD v1.2


# zip_files <- list.files(paste0(data_wd,"/Ranges/MAMMALS_MDD"), pattern = "\\.zip$", full.names = TRUE)
# 
# for (file in zip_files) {
#   unzip(file, exdir = paste0(data_wd,"/Ranges/MAMMALS_MDD/Unzipped"))
# }

#Read and merge
#gpkg_files <- list.files(paste0(data_wd,"/Ranges/MAMMALS_MDD/Unzipped"), pattern = "\\.gpkg$", full.names = TRUE)
#vec_list <- lapply(gpkg_files, vect)
#merged_vect <- do.call(rbind, vec_list)

#writeVector(merged_vect, paste0(data_wd,"/Ranges/MAMMALS_MDD/MDD_Global.gpkg"), filetype = "GPKG")

#############  B. READ MDD LIST #############

MDD_GLOBA1.2<-read.csv(paste0(data_wd, "/Ranges/MAMMALS_MDD/MDD_v1.2_all_6485species.csv"), encoding = "utf-8") #6485 OLD
MDD_GLOBA1.2$sciName <- gsub("_", " ", MDD_GLOBA1.2$sciName)

MDD_GLOBAL2.3<-read.csv(paste0(data_wd, "/Lists/List of Mammals/MDD/MDD_v2.3_6836species.csv"), encoding = "utf-8") #6836 NEWEST
MDD_GLOBAL2.3$sciName <- gsub("_", " ", MDD_GLOBAL2.3$sciName)

MDD_CO<-MDD_GLOBAL2.3%>%
  filter(grepl("Colombia", countryDistribution))          # v2.3 533  //  v1.2  517
MDD_EC<-MDD_GLOBAL2.3%>%
  filter(grepl("Ecuador|Galápagos", countryDistribution)) # v2.3 461  //  v1.2  415
MDD_PE<-MDD_GLOBAL2.3%>%
  filter(grepl("Peru", countryDistribution))              # v2.3 580  //  v1.2  550
MDD_BO<-MDD_GLOBAL2.3%>%
  filter(grepl("Bolivia", countryDistribution))           # v2.3 420  //  v1.2  409
MDD_ME<-MDD_GLOBAL2.3%>%
  filter(grepl("Mexico", countryDistribution))            # v2.3 590  //  v1.2  560


#############  C. COMPARE DATABASES #############

#Are all country ranges OK? Is there any missing range?
#Global to Country List

match_spp<- MDD_Global_Ranges[MDD_Global_Ranges$sciname %in% MDD_CO$sciName]

# 2. Remove duplicates
match_spp_clean<- aggregate(
  match_spp,                            
  by="sciname",
  fun= "first"
)

#Colombia   IUCN  437   //   MDD 2.3   480   //  1.2   517  // iNat 170 // spat IUCN 541 // spat MDD1.2 
#Ecuador    IUCN  361   //   MDD 2.3   393   //  1.2   415 // iNat 147 // spat 
#Peru       IUCN  457   //   MDD 2.3   513   //  1.2   549 // iNat 163 // spat 
#Bolivia    IUCN  359   //   MDD 2.3   391   //  1.2   409 // iNat 125 // spat 
#Mexico     IUCN  474   //   MDD 2.3   518   //  1.2   557 // iNat 257 // spat 
#ALL 1430 species


writeVector(match_spp, paste0(data_wd,"/Ranges/MAMMALS_MDD/MDD1_2_Colombia.gpkg"), overwrite=TRUE)

write.csv(MDD_ME, paste0(data_wd,"/Lists/List of Mammals/MDD2_3_Mexico.csv")) #Save country lists

#Verifying numbers
miss<-setdiff(MDD_ME$sciName,match_spp_clean$sci_name)
any(Global_Ranges_Total$sci_name=="Philander vossi")
subset_species <- Global_Ranges_Total[grepl("Philander", Global_Ranges_Total$sci_name), ]

#############  D. READ OFFICIAL LISTS #############


OL_CO<-read.csv(paste0(data_wd, "/Lists/List of Mammals/Oficial Lists/Mammals_Colombia.csv"), encoding = "utf-8") #553

match_spp<- iNat_Ranges[iNat_Ranges$name %in% OL_CO$scientificName]



#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

#### ALTERNATIVE PATH WITH SPATIAL MATCH ####


# Download GADM boundaries for Colombia (level 0 = country)
gadm_col <- gadm("Colombia", level = 0, path = "CountryBoundaries/")
Gorgona <- vect("Data/CountryBoundaries/Gorgona/WDPA_WDOECM_Nov2025_Public_10754_shp-polygons.shp")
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
Ranges_in_AOI <- relate(Global_Ranges_Total, all_countries, relation="intersects")

# 2. Get overlapping ranges
Ranges_in_AOI2 <- Global_Ranges_Total[Ranges_in_AOI]

writeVector(Ranges_in_AOI2, "Data/Ranges/MAMMALS_IUCN/IUCN_ALL_spatial.gpkg", overwrite=TRUE)
IUCN_ALL_spatial <- vect("Data/Ranges/MAMMALS_IUCN/IUCN_ALL_spatial.gpkg")

match_spp_clean<- aggregate(
  IUCN_ALL_spatial,                            
  by="sci_name",
  fun= "first"
)




MDD_COL_list <- read.csv("Data/Lists/List of Mammals/MDD1_2_Colombia.csv")
MDD_ECU_list <- read.csv("Data/Lists/List of Mammals/MDD1_2_Ecuador.csv")
MDD_PER_list <- read.csv("Data/Lists/List of Mammals/MDD1_2_Peru.csv")
MDD_BOL_list <- read.csv("Data/Lists/List of Mammals/MDD1_2_Bolivia.csv")
MDD_MEX_list <- read.csv("Data/Lists/List of Mammals/MDD1_2_Mexico.csv")

MDD_all_list<-rbind(MDD_COL_list,
                    MDD_ECU_list,
                    MDD_PER_list,
                    MDD_BOL_list,
                    MDD_MEX_list)

MDD_all_list_unique<-MDD_all_list%>%
  distinct(sciName)


MDD_COL_range <- vect("Data/Ranges/MAMMALS_MDD/MDD_Colombia_spatial.gpkg")
MDD_COL_range_df<-values(MDD_COL_range)
MDD_ECU_range <- vect("Data/Ranges/MAMMALS_MDD/MDD_Ecuador_spatial.gpkg")
MDD_ECU_range_df<-values(MDD_ECU_range)
MDD_PER_range <- vect("Data/Ranges/MAMMALS_MDD/MDD_Peru_spatial.gpkg")
MDD_PER_range_df<-values(MDD_PER_range)
MDD_BOL_range <- vect("Data/Ranges/MAMMALS_MDD/MDD_Bolivia_spatial.gpkg")
MDD_BOL_range_df<-values(MDD_BOL_range)
MDD_MEX_ranget <- vect("Data/Ranges/MAMMALS_MDD/MDD_Mexico_spatial.gpkg")
MDD_MEX_range_df<-values(MDD_MEX_ranget)


MDD_all_range<-rbind(MDD_COL_range_df,
                    MDD_ECU_range_df,
                    MDD_PER_range_df,
                    MDD_BOL_range_df,
                    MDD_MEX_range_df)

MDD_all_range_unique<-MDD_all_range%>%  ###1430 spp across five countries
  distinct(sciname)

