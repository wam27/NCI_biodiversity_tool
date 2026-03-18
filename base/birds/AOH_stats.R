#AOH ANALYSIS
library(data.table)
library(dplyr)
library(terra)

setwd("D:/Projects2026/NCI_2026/")


# 2. Base directory
base_dir <- "Data/AOHs/Huang_2021/myapp/data/Polygons/Species AOH/"

AOH_list <- fread("Data/AOHs/Birds_ENM_AOH_analysis.csv")


AOH_Huang_50<- AOH_list%>%
  filter(Area_km2<=50000, !is.na(AOH_km2_H))
species_50 <- AOH_Huang_50$short_name

AOH_Huang_100 <- AOH_list%>%
  filter(Area_km2<=100000, !is.na(AOH_km2_H))


#---------------------------
# 2. FUNCTION
#---------------------------

rasterize_species <- function(sp_name) {
  
  # Find shapefiles matching species name
  shp_path <- paste0(
    base_dir, sp_name, "_poly.shp")
  
  if (length(shp_path) == 0) {
    message("No shapefile: ", sp_name)
    return(NULL)
  }
  
  # Read all matching shapefiles
  v <- vect(shp_path)
  
  # Reproject if needed
  if (!same.crs(v, template)) {
    v <- project(v, template)
  }
  
  # Crop template locally (avoid overwriting global template!)
  template_sp <- crop(template, ext(v))
  
  # Rasterize
  r <- rasterize(v, template_sp, field = 1, background = 0)
  
  return(r)
}

#---------------------------
# 3. PROCESS ALL SPECIES
#---------------------------

rasters_list <- lapply(species_list, rasterize_species)

names(rasters_list) <- species_list

# Remove NULLs
rasters_list <- rasters_list[!sapply(rasters_list, is.null)]