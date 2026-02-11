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
data_wd<-setwd("D:/Projects2026/NCI_2026/")

# 1. Get global ranges
global_gpkg_path <- paste0("Data/Ranges/BIRDS_HBW_Birdlife/species/BOTW_2025.gpkg")
Global_Ranges <- vect(global_gpkg_path, layer = "all_species")


#############  B. READ COUNTRY LISTS #############

#What is the most reliable list?
#Official list, SACC, HBW, Avilist?

HBW_CO<-read.csv(paste0("/Lists/List of Birds/HBW-Birdlife/HBW_Colombia.csv")) #2060
HBW_EC<-read.csv(paste0("/Lists/List of Birds/HBW-Birdlife/HBW_Ecuador.csv")) #1759
HBW_PE<-read.csv(paste0("/Lists/List of Birds/HBW-Birdlife/HBW_Peru.csv")) #1964
HBW_BO<-read.csv(paste0("/Lists/List of Birds/HBW-Birdlife/HBW_Bolivia.csv")) #1497
HBW_ME<-read.csv(paste0("/Lists/List of Birds/HBW-Birdlife/HBW_Mexico.csv")) #1162


HBW_ALL<- rbind(HBW_CO,
                HBW_EC,
                HBW_PE,
                HBW_BO,
                HBW_ME)
HBW_ALL<- unique(HBW_ALL, by="sci_name")   #3568 with 6118 ranges


#############  C. COMPARE DATABASES #############

#Are all country ranges ok? Is there any missing range?
#Global to Country List

match_spp<- Global_Ranges[Global_Ranges$sci_name %in% HBW_ALL$Scientific.name]

# 2. Remove duplicates
match_spp_clean<- aggregate(
  match_spp,                            
  by="sci_name",
  fun= "first"
)

writeVector(match_spp, paste0("/Ranges/BIRDS_HBW_Birdlife/species/HBW_BL_ALL.gpkg"), overwrite=TRUE)


#HBW for all countries is the best match for global ranges. 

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

