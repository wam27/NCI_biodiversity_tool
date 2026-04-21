library(terra)
library(data.table)
library(stringr)
library(dplyr)


#-------------------------
# SET WORKING DIRECTORY
#-------------------------

setwd("dir_path") #Change to your working directory

source("dir_path/points_multi.R")  #Load script points_multi. This script works for several layers at a time

AOI1 <- vect("dir_path/Potenciales_2026_2030.shp") #Replace with protected areas
AOI1$ca_id   <- seq_len(nrow(AOI1))  #create number sequence

occ_mcepb_full<-fread("Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_Master_full.csv") #Load occurrences csv

# ── Convert to SpatVector ─────────────────────────────────────────────────────
occ_sv <- terra::vect(
  occ_mcepb_full,
  geom  = c("longitude", "latitude"),
  crs   = "EPSG:4326"
)                                            #Convert to spatial

# ── Run intersection ──────────────────────────────────────────────────────────
results <- POINTS_MULTI(
  points     = occ_sv,
  layers     = list(potenciales = AOI1),
  id_fields = list(potenciales = "ca_id"),
  extra_cols = NULL
)                                                    #Run script


full_occ<-results$all_spp_pa                         #get results
