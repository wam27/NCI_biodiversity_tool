#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

#########################  BIODIVERSITY TOOL  #################################

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


#This tool will show biodiversity indicators within protected areas in the 
#Tropical Andes. We will get info on species richness, biodiversity indicators, 
#and threats.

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


#############  B. READ COUNTRY LISTS #############

#What is the most reliable list?
#Official list, SACC, HBW, Avilist?

HBW_CO<-read.csv(paste0("Data/Lists/List of Birds/HBW-Birdlife/HBW_Colombia.csv")) #2060
HBW_EC<-read.csv(paste0("Data/Lists/List of Birds/HBW-Birdlife/HBW_Ecuador.csv")) #1759
HBW_PE<-read.csv(paste0("Data/Lists/List of Birds/HBW-Birdlife/HBW_Peru.csv")) #1964
HBW_BO<-read.csv(paste0("Data/Lists/List of Birds/HBW-Birdlife/HBW_Bolivia.csv")) #1497
HBW_ME<-read.csv(paste0("Data/Lists/List of Birds/HBW-Birdlife/HBW_Mexico.csv")) #1162


HBW_ALL<- rbind(HBW_CO,
                HBW_EC,
                HBW_PE,
                HBW_BO,
                HBW_ME) 

HBW_ALL_df <- HBW_ALL%>%
  distinct(sci_name=Scientific.name, .keep_all = TRUE)                             #3570 species

write.csv(HBW_ALL_df, "Data/Lists/List of Birds/HBW-Birdlife/HBW_MCEPB_3570.csv")
#############  C. COMPARE DATABASES #############

#Are all country ranges ok? Is there any missing range?
#Global to Country List

match_spp<- Global_Ranges[Global_Ranges$sci_name %in% HBW_ALL_df$sci_name]  #6118 ranges
match_spp2 <- rbind(match_spp,Global_Ranges[Global_Ranges$sci_name == "Celeus torquatus", ]) #6119 ranges

#Get only those ranges touching all countries limits
country_limits <- vect("Data/CountryBoundaries/MCEPB.gpkg")
country_limits_buff <- buffer(country_limits, width = 1000)


match_spp3 <- relate(match_spp2, country_limits_buff, relation="intersects")
match_spp4 <- match_spp2[match_spp3]     

N_spp<-length(unique(match_spp4$sci_name))                                                  #3569 spp

#Two additional species did not match with ranges: Celeus occientalis (Celeus torquatus occidentalis) and Pyrocephalus dubius (Pyrocephalus nanus dubius). 
#They are recently treated as subspecies of C. torquatus and P. nanus respectively. 
#We follow most recent treatments considering only species level taxonomy. 
#P. nanus is included in all country lists but C. torquatus is not. 
#We manually add C. torquatus range so that final list contains 3569 species among five countries.

writeVector(match_spp2, paste0("Data/Ranges/BIRDS_HBW_Birdlife/species/HBW_BL_MCEPB_3569.gpkg"), overwrite=TRUE)


#HBW for all countries is the best match for global ranges. While by spatial overlapping with all countries boundaries we get
#3473 spp with HBW country lists we get 3569 spp.

#Global ranges for Colombia contain 2059 out of 2060 ranges.
#The only missing species is Celeus occidentalis which appears as C. torquatus.

#Global ranges for Ecuador contain 1757 out of 1759 ranges. 
#Two species are not included in HBW. 
#C. occidentalis as in Colombia which appears as C. torquatus. 
#Pyrocephalus dubius appears as P. nanus in HBW.

#Global ranges for Peru contain 1963 out of 1964 ranges. 
#The only missing species is Celeus occidentalis which appears as C. torquatus.

#Global ranges for Bolivia contain 1496 out of 1497 ranges. 
#The only missing species is Celeus occidentalis which appears as C. torquatus.

#Global ranges for Mexico contain 1162 out of 1162 ranges.
