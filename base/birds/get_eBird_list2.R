#-------------------------
# LOAD PACKAGES
#-------------------------
library(auk)
library(dplyr)
library(terra)
library(stringr)

#-------------------------
# SET WORKING DIRECTORY
#-------------------------
setwd("D:/Projects2026/NCI_2026/")

#-------------------------
# READ FILTERED DATA INTO R
#-------------------------
ebd_data_col <- read_ebd("Data/Occurrences/eBird/mecpb_occ/ebd_Colombia_complete.txt")
ebd_data_ecu <- read_ebd("Data/Occurrences/eBird/mecpb_occ/ebd_Ecuador_complete.txt")
ebd_data_per<- read_ebd("Data/Occurrences/eBird/mecpb_occ/ebd_Peru_complete.txt")
ebd_data_bol<- read_ebd("Data/Occurrences/eBird/mecpb_occ/ebd_Bolivia_complete.txt")
ebd_data_mex<- read_ebd("Data/Occurrences/eBird/mecpb_occ/ebd_Mexico_complete.txt")





# ===============================
# 2. Species list
# ===============================

species_1 <- read.csv("Data/Lists/List of Birds/eBird/eBird_Col_1955.csv", stringsAsFactors = FALSE)
species_2 <- read.csv("Data/Lists/List of Birds/eBird/eBird_Ecu_1708.csv", stringsAsFactors = FALSE)
species_3 <- read.csv("Data/Lists/List of Birds/eBird/eBird_Per_1892.csv", stringsAsFactors = FALSE)
species_4 <- read.csv("Data/Lists/List of Birds/eBird/eBird_Bol_1432.csv", stringsAsFactors = FALSE)
species_5 <- read.csv("Data/Lists/List of Birds/eBird/eBird_Mex_1135.csv", stringsAsFactors = FALSE)


# ===============================
# 3. Get occurrences from lists
# ===============================


spp_col <- species_1%>%
  left_join(ebd_data_col, by=c("sci_name"="scientific_name"))
