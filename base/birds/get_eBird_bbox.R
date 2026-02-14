#-------------------------
# LOAD PACKAGES
#-------------------------
library(terra)
library(sf)
library(dplyr)
library(auk)
library(R.utils)

setwd("D:/Projects2026/NCI_2026/")

#-------------------------
# LOAD AREA OF INTEREST
#-------------------------
# AOI must be vector polygon
aoi <- vect("Data/CountryBoundaries/MCEPB.gpkg")                                    # Area of Interest (any polygon where richness needs to be estimated)                                    
aoi <- buffer(aoi, width = 1000) 

# Ensure geographic CRS (required for eBird)
aoi <- project(aoi, "EPSG:4326")

# Extract bounding box
bb <- ext(aoi)
bbox_vec <- c(xmin(bb), ymin(bb), xmax(bb), ymax(bb))

#-------------------------
# LOAD EBD REFERENCE
#-------------------------
ebd_file <- "Data/Occurrences/eBird/ebd_rel2025.txt"
ebd <- auk_ebd(ebd_file)

#-------------------------
# STEP 1: BOUNDING BOX FILTER
#-------------------------
bbox_output <- "Data/Occurrences/eBird/temp_bbox.txt"

ebd_bbox <- auk_bbox(ebd, bbox = bbox_vec)

auk_filter(ebd_bbox,
           file = bbox_output,
           overwrite = TRUE)

#-------------------------
# STEP 2: READ FILTERED DATA
#-------------------------
ebd_data <- read_ebd(bbox_output)

#-------------------------
# STEP 3: TRUE SPATIAL INTERSECTION
#-------------------------

ebd_vect <- vect(ebd_data, geom = c("longitude", "latitude"), crs = "EPSG:4326")


# Keep only points inside AOI
ebd_aoi  <- ebd_vect[aoi]

#-------------------------
# STEP 4: SPLIT BY SPECIES
#-------------------------
unique_species <- unique(ebd_aoi$scientific_name)

#dir.create("Data/Occurrences/eBird/mecpb_occ", showWarnings = FALSE)

for (sp in unique_species) {
  
  sp_data <- ebd_aoi %>%
    filter(scientific_name == sp)
  
  # Create safe filename
  sp_code <- gsub(" ", "_", sp)
  
  write.table(
    st_drop_geometry(sp_data),
    file = paste0("Data/Occurrences/eBird/mecpb_occ/", sp_code, "_ebird.txt"),
    sep = "\t",
    row.names = FALSE,
    quote = FALSE
  )
}

#-------------------------
# REPORT
#-------------------------
cat("Total species in AOI:", length(unique_species), "\n")
