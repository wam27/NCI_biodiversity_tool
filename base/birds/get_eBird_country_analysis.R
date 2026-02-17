#-------------------------
# LOAD PACKAGES
#-------------------------
library(auk)
library(dplyr)
library(terra)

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

#__________________________________________________________________________

#Analysis

#Country
ebd_data_appr <- ebd_data_mex %>%         
  filter(approved == "TRUE")

#Transform to spatial
ebd_vect <- vect(ebd_data_appr, geom = c("longitude", "latitude"),
                 crs  = "EPSG:4326")

#Area of interest
#AOI1 <- vect("Data/CountryBoundaries/MCEPB.gpkg")
AOI2 <- vect("Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp")

#Intersect poinst with area of interest
ebd_aoi  <- ebd_vect[AOI2]
ebd_aoi_df <- as.data.frame(ebd_aoi) 

write.csv(ebd_aoi_df, "Data/Occurrences/eBird/eBird_AOI/NCI_MEX_304.csv")


#_______________________
#Load filtered data

ebd_aoi_col<- read.csv("Data/Occurrences/eBird/eBird_AOI/NCI_COL_1098.csv", fileEncoding = "latin1")

# Load R function that computes species–PA relationships
path_function <- "Scripts/Git/NCI_biodiversity_tool/base/complete_scripts/"
ranges_pa <- dget(file.path(path_function, "Ranges_in_PA_fun.R"))






spp_name<- ebd_data_approved$scientific_name

# Running function
r_pa <- ranges_pa(ebd_vect, spp_name, AOI2) 