library(sf)
library(janitor)

# Load your RDS files
rds_path <- "Data/RDS/"
geojson_path <- "Data/GeoJSON/"
dir.create(geojson_path, showWarnings = FALSE)

layers <- list(
  list(file = "countries_sf.rds",   name = "countries"),
  list(file = "pa_sf.rds",          name = "pa"),
  list(file = "programs_sf.rds",    name = "programs"),
  list(file = "potenciales_sf.rds", name = "potenciales"),
  list(file = "wdpa_sf.rds",        name = "wdpa"),
  list(file = "kba_sf.rds",         name = "kba"),
  list(file = "wdpa_display_sf.rds",name = "wdpa_display")
)

for (lyr in layers) {
  cat("Converting", lyr$name, "...\n")
  sf_obj <- readRDS(paste0(rds_path, lyr$file))
  
  out_path <- paste0(geojson_path, lyr$name, ".geojson")
  st_write(sf_obj, out_path, 
           driver = "GeoJSON", 
           delete_dsn = TRUE,
           quiet = TRUE)
  
  cat("  Size:", format(file.size(out_path), big.mark=","), "bytes\n")
}
cat("All GeoJSON files created!\n")
