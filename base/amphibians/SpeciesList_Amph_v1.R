#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

#########################  BIODIVERSITY TOOL AMPHIBIANS ########################

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

#### READ ME ####

#This tool will show biodiversity indicators within protected areas in the 
#Tropical Andes. We will get info on species richness, biodiversity indicators, 
#and threats.

### GOAL ###

#For amphibians, we only have access to the IUCN ranges. These are available in two
#parts, so I called them and merged them for the analysis.

#We have access to two large databases: one from Amphibian Species of the World (ASW; updated)
# and one from the Amphibian Web. I tried to see what databases matches better IUCN ranges.
#I ended up merging both databases keeping unique species and synonyms. When matching with
#IUCN ranges it will keep one of two synonyms. So no species is duplicated.
#I show number of species using each database and for the merged one, which ultimately matches more species.

#I also generate ranges based on spatial match for each country, using country boundaries.


#MAIN METHOD
#>>>>>>>>>
#IUCN ranges match global taxonomy databases
#IUCN ranges match country boundaries
#Taxonomy is based on both ASW and AWEB. However, ASW seems to be most updated.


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
AMPH_IUCN_Ranges1 <- vect("Data/Ranges/AMPHIBIANS_IUCN/AMPHIBIANS_PART1.shp")
AMPH_IUCN_Ranges2 <- vect("Data/Ranges/AMPHIBIANS_IUCN/AMPHIBIANS_PART2.shp")

AMPH_Ranges_Total <- rbind(AMPH_IUCN_Ranges1,AMPH_IUCN_Ranges2)


#############  B. READ ASW LISTS #############

ASW_CO<-read.csv("Data/Lists/List of Amphibians/ASW/ASW_Colombia.csv", encoding = "utf-8")  # ASW 864 
ASW_EC<-read.csv("Data/Lists/List of Amphibians/ASW/ASW_Ecuador.csv", encoding = "utf-8")   # ASW 698 
ASW_PE<-read.csv("Data/Lists/List of Amphibians/ASW/ASW_Peru.csv", encoding = "utf-8")     # ASW 692  
ASW_BO<-read.csv("Data/Lists/List of Amphibians/ASW/ASW_Bolivia.csv", encoding = "utf-8")  # ASW 279  
ASW_ME<-read.csv("Data/Lists/List of Amphibians/ASW/ASW_Mexico.csv", encoding = "utf-8")   # ASW 421  

ASW_ALL <- rbind(ASW_CO,
                 ASW_EC,
                 ASW_PE,
                 ASW_BO,
                 ASW_ME)

ASW_ALL2 <- ASW_ALL%>%
  select(Cod, sci_name)%>%
  distinct(sci_name)

#############  C. READ AWEB LISTS #############

AWEB_CO<-read.csv("Data/Lists/List of Amphibians/AmphibiaWeb/AWEB_Colombia.csv", encoding = "utf-8")  # AWEB 842
AWEB_EC<-read.csv("Data/Lists/List of Amphibians/AmphibiaWeb/AWEB_Ecuador.csv", encoding = "utf-8")   # AWEB 715
AWEB_PE<-read.csv("Data/Lists/List of Amphibians/AmphibiaWeb/AWEB_Peru.csv", encoding = "utf-8")     #  AWEB  688
AWEB_BO<-read.csv("Data/Lists/List of Amphibians/AmphibiaWeb/AWEB_Bolivia.csv", encoding = "utf-8")  #  AWEB  265
AWEB_ME<-read.csv("Data/Lists/List of Amphibians/AmphibiaWeb/AWEB_Mexico.csv", encoding = "utf-8")   #  AWEB  418

AWEB_ALL <- rbind(AWEB_CO,
                  AWEB_EC,
                  AWEB_PE,
                  AWEB_BO,
                  AWEB_ME)

AWEB_ALL2 <- AWEB_ALL%>%
  select(Cod, sci_name, Photo, Sound,
         IUCN.Red.List.Status, Vernacular.Name, Family, Order)%>%
  distinct(sci_name, .keep_all = TRUE)


#############  D. MERGE ASW & AWEB LISTS #############

ASW_AWEB_CO <- merge(ASW_CO, AWEB_CO, by = "sci_name", all = TRUE)
ASW_AWEB_EC <- merge(ASW_EC, AWEB_EC, by = "sci_name", all = TRUE)
ASW_AWEB_PE <- merge(ASW_PE, AWEB_PE, by = "sci_name", all = TRUE)
ASW_AWEB_BO <- merge(ASW_BO, AWEB_BO, by = "sci_name", all = TRUE)
ASW_AWEB_ME <- merge(ASW_ME, AWEB_ME, by = "sci_name", all = TRUE)

ASW_AWEB_ALL <- merge(ASW_ALL2, AWEB_ALL2, by = "sci_name", all = TRUE)


#############  E. COMPARE DATABASES #############

#Are all country ranges OK? Is there any missing range?
#Global to Country List

country_db<-ASW_AWEB_EC

sci_name_ranges<- AMPH_Ranges_Total$sci_name
sci_name_country<- country_db$sci_name



match_spp<- AMPH_Ranges_Total[sci_name_ranges %in% sci_name_country]

# 2. Remove duplicates
match_spp_clean2<- aggregate(
  match_spp,                            
  by="sci_name",
  fun= "first"
)


writeVector(match_spp, paste0(data_wd,"/Ranges/AMPHIBIANS_IUCN/IUCN_ASW_AWEB_Mexico.gpkg"), overwrite=TRUE)

write.csv(match_spp_clean, paste0(data_wd, "/Lists/List of Amphibians/ASW_AWEB_Mexico_v1.csv"))



#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

#### ALTERNATIVE PATH WITH SPATIAL MATCH ####


#############  A. GADM BOUNDARIES #############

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
all_countries[1, 1] <- "COL"
all_countries[1, 2] <- "Colombia"

all_countries <- aggregate(all_countries, dissolve = TRUE)

#############  B. OVERLAP #############


# 1. Filter polygons that intersect with AOI
Ranges_in_AOI <- relate(AMPH_Ranges_Total, all_countries, relation="intersects")

# 2. Get overlapping ranges
Ranges_in_AOI2 <- AMPH_Ranges_Total[Ranges_in_AOI]  

match_spp_clean<- aggregate(
  Ranges_in_AOI2,                            
  by="sci_name",
  fun= "first"
)

writeVector(Ranges_in_AOI2, paste0(data_wd,"/Ranges/AMPHIBIANS_IUCN/IUCN_spatial_ALL.gpkg"), overwrite=TRUE)

#NUMBER OF RECORDS FOR EACH METHOD
#Colombia   ASW  800   //  AWEB  760 // ASW-AWEB  847 // spatial 866
#Ecuador    ASW  620   //  AWEB  624 // ASW-AWEB  650 // spatial 642
#Peru       ASW  623   //  AWEB  604 // ASW-AWEB  643 // spatial 691
#Bolivia    ASW  269   //  AWEB  245 // ASW-AWEB  297 // spatial 321
#Mexico     ASW  397   //  AWEB  367 // ASW-AWEB  412 // spatial 424
#All                                                  // spatial 2130 with 2505 ranges  

