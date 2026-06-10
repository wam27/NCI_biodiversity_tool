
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


template <- rast(
  xmin = -180, xmax = 180,
  ymin = -90, ymax = 90,
  resolution = 0.01,   # coarser = manageable size
  crs = "EPSG:4326"
)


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

rasters_list <- lapply(species_50, rasterize_species)


align_raster <- function(r, template) {
  
  # Reproject if CRS differs
  if (!same.crs(r, template)) {
    r <- project(r, template)
  }
  
  # Resample to match resolution + grid
  if (!compareGeom(r, template, stopOnError = FALSE)) {
    r <- resample(r, template, method = "near")
  }
  
  return(r)
}


aligned_list <- lapply(rasters_list, align_raster, template = template)

r_stack <- rast(aligned_list)
richness <- sum(r_stack, na.rm=TRUE)

writeRaster(
  richness,
  "Data/AOHs/Huang_2021/AOH_50k_v2.tif",
  overwrite = TRUE,
  datatype = "INT2U",
  gdal = c(
    "COMPRESS=LZW",
    "TILED=YES"
  )
)

system("gdaladdo -r average Data/AOHs/Huang_2021/AOH_50k_v2.tif 2 4 8 16 32")


# Aggregate
r_5km <- aggregate(richness, fact=5, fun=sum)

# Save optimized
writeRaster(
  r_5km,
  "Data/AOHs/Huang_2021/AOH_50k_v2_5km.tif",
  overwrite=TRUE,
  datatype="INT2U",
  gdal=c("COMPRESS=LZW","TILED=YES")
)

# Add pyramids
system("gdaladdo -r average Data/AOHs/Huang_2021/AOH_50k_v2_5km.tif 2 4 8 16")


# Aggregate
r_10km <- aggregate(richness, fact=10, fun=sum)

# Save optimized
writeRaster(
  r_10km,
  "Data/AOHs/Huang_2021/AOH_50k_v2_10km.tif",
  overwrite=TRUE,
  datatype="INT2U",
  gdal=c("COMPRESS=LZW","TILED=YES")
)

# Add pyramids
system("gdaladdo -r average Data/AOHs/Huang_2021/AOH_50k_v2_10km.tif 2 4 8")
