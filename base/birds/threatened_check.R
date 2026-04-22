library(sf)
library(dplyr)

setwd("//NASWIL/home/NCI_2026")
gpkg_path <- "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/BOTW_MCEPB_3473.gpkg"

# Check what layers exist inside the GeoPackage
layers <- st_layers(gpkg_path)
print(layers)

# Read just the first 5 rows to inspect column structure
sample <- st_read(gpkg_path, layer = layers$name[1]) |>
  head(5)

# Print column names and CRS
cat("Columns:\n")
print(names(sample))
cat("\nCRS:\n")
print(st_crs(sample))
cat("\nSample rows:\n")
print(st_drop_geometry(sample))



# How many threatened species are in your master data?
library(data.table)
library(janitor)

master <- fread(
  "Z:/NCI_2026/Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/master_bird_ranges_3473.csv"
) |> clean_names() |>
  rename(iucn = category) |>
  filter(origin == 1, presence == 1, seasonal <= 3,
         iucn %in% c("CR", "EN", "VU"))

cat("Unique threatened species:", n_distinct(master$sci_name), "\n")
cat("Unique PAs (layer = pa):",   n_distinct(master$poly_id[master$layer == "pa"]), "\n")
cat("Unique WDPA:",               n_distinct(master$poly_id[master$layer == "wdpa"]), "\n")



source("Scripts/Git/NCI_biodiversity_tool/base/birds/compute_intersections.R")

