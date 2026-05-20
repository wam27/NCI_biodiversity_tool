# ============================================================================
# NCI THREAT ANALYSIS — STEP 2: SPATIAL PREPARATION
# ============================================================================
# Purpose:  Create buffer zones (donuts) around priority conservation areas,
#           removing overlap with other protected areas (NCI + WDPA).
#           Exports clean inside/outside polygons for GEE analysis.
#
# Inputs:   priority_areas.gpkg       (from Step 1)
#           NCI PA shapefile          (all 184 conservation units)
#           WDPA shapefile            (national protected areas)
#
# Outputs:  threat_inside_polygons.geojson   — PA interiors for GEE
#           threat_buffer_05km.geojson       — 5 km donut buffers
#           threat_buffer_10km.geojson       — 10 km donut buffers
#           threat_buffer_25km.geojson       — 25 km donut buffers
#           spatial_summary.csv              — area statistics
#
# Author:   Wilderson Medina PhD / NCI Biodiversity Assessment
# Date:     April 2026
# ============================================================================

library(tidyverse)
library(sf)

sf::sf_use_s2(FALSE)

# ─────────────────────────────────────────────────────────────────────────────
# 1. CONFIGURATION
# ─────────────────────────────────────────────────────────────────────────────

# Input paths
PRIORITY_GPKG  <- "Data/Threat_Analysis/priority_areas.gpkg"
PA_SHAPEFILE   <- "Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp"
WDPA_SHAPEFILE <- "Data/Protected_Areas/WDPA/WDPA_MCEPB.shp"

# Output directory
OUTPUT_DIR <- "Data/Threat_Analysis/Spatial"
dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)

# Buffer distances in meters
BUFFER_DISTANCES <- c(5000, 10000, 25000)  # 5 km, 10 km, 25 km

# Equal-area projection for South America (used for buffering)
# Albers Equal Area centered on NCI's operating region
EA_CRS <- "+proj=aea +lat_1=-4 +lat_2=6 +lat_0=1 +lon_0=-75 +datum=WGS84"

# ─────────────────────────────────────────────────────────────────────────────
# 2. LOAD SPATIAL DATA
# ─────────────────────────────────────────────────────────────────────────────

cat("Loading priority areas...\n")
priority_sf <- st_read(PRIORITY_GPKG, layer = "priority_areas", quiet = TRUE) |>
  st_make_valid()
cat(sprintf("  → %d priority conservation areas\n", nrow(priority_sf)))

cat("Loading ALL NCI conservation areas...\n")
all_pa_sf <- st_read(PA_SHAPEFILE, quiet = TRUE) |>
  st_zm(drop = TRUE) |>
  st_make_valid()
cat(sprintf("  → %d total NCI areas\n", nrow(all_pa_sf)))

cat("Loading WDPA protected areas...\n")
wdpa_sf <- st_read(WDPA_SHAPEFILE, quiet = TRUE) |>
  st_zm(drop = TRUE) |>
  st_make_valid()
cat(sprintf("  → %d WDPA areas\n", nrow(wdpa_sf)))

# ─────────────────────────────────────────────────────────────────────────────
# 3. CREATE UNIFIED "PROTECTED MASK"
# ─────────────────────────────────────────────────────────────────────────────
# We need to remove ALL protected areas from buffer zones, not just NCI.
# This ensures the buffer represents truly unprotected land.

cat("\nBuilding unified protected area mask...\n")
cat("  (This may take a few minutes for large datasets)\n")

# Project everything to equal area
priority_proj <- st_transform(priority_sf, EA_CRS)
all_pa_proj   <- st_transform(all_pa_sf, EA_CRS)
wdpa_proj     <- st_transform(wdpa_sf, EA_CRS)

# Dissolve all NCI PAs into one multipolygon
cat("  → Dissolving NCI areas...\n")
all_pa_union <- st_union(all_pa_proj) |> st_make_valid()

# Dissolve WDPA into one multipolygon
cat("  → Dissolving WDPA areas...\n")
wdpa_union <- st_union(wdpa_proj) |> st_make_valid()

# Combine into single "any protection" mask
cat("  → Combining into unified mask...\n")
protected_mask <- st_union(all_pa_union, wdpa_union) |> st_make_valid()

cat("  ✓ Protected mask created\n")

# ─────────────────────────────────────────────────────────────────────────────
# 4. CREATE BUFFER DONUTS FOR EACH PRIORITY AREA
# ─────────────────────────────────────────────────────────────────────────────

cat("\nCreating buffer zones...\n")

# Function to create a clean donut buffer for a single PA
create_donut <- function(pa_geom, buffer_dist, protected_mask) {
  # 1. Buffer the PA
  buffered <- st_buffer(pa_geom, dist = buffer_dist)

  # 2. Remove the PA itself (create donut)
  donut <- st_difference(buffered, pa_geom)

  # 3. Remove all protected areas from the donut
  # This ensures we compare protected vs. UNPROTECTED land
  donut_clean <- tryCatch(
    st_difference(donut, protected_mask) |> st_make_valid(),
    error = function(e) {
      warning("  ⚠ Geometry error in st_difference, trying with buffer(0)...")
      donut_fixed <- st_buffer(donut, 0)
      mask_fixed  <- st_buffer(protected_mask, 0)
      st_difference(donut_fixed, mask_fixed) |> st_make_valid()
    }
  )

  return(donut_clean)
}

# Process each buffer distance
buffer_results <- list()

for (dist_m in BUFFER_DISTANCES) {
  dist_km <- dist_m / 1000
  cat(sprintf("\n  Processing %d km buffers...\n", dist_km))

  buffer_list <- list()

  for (i in seq_len(nrow(priority_proj))) {
    pa_name <- priority_proj$poly_id[i]
    cat(sprintf("    [%d/%d] %s... ", i, nrow(priority_proj), pa_name))

    pa_geom <- st_geometry(priority_proj[i, ])

    donut <- tryCatch({
      create_donut(pa_geom, dist_m, protected_mask)
    }, error = function(e) {
      cat(sprintf("ERROR: %s\n", e$message))
      return(NULL)
    })

    if (is.null(donut) || st_is_empty(donut)) {
      cat("no unprotected buffer land\n")
      next
    }

    donut_area_km2 <- as.numeric(st_area(donut)) / 1e6
    cat(sprintf("%.1f km² unprotected buffer\n", donut_area_km2))

    buffer_list[[i]] <- st_sf(
      poly_id        = pa_name,
      pais           = priority_proj$pais[i],
      tier           = priority_proj$tier[i],
      buffer_km      = dist_km,
      buffer_area_km2 = donut_area_km2,
      geometry       = donut
    )
  }

  # Combine all buffers for this distance
  buffer_sf <- do.call(rbind, buffer_list[!sapply(buffer_list, is.null)])
  buffer_results[[as.character(dist_km)]] <- buffer_sf

  cat(sprintf("  ✓ %d km buffers: %d areas with valid unprotected buffer zones\n",
              dist_km, nrow(buffer_sf)))
}

# ─────────────────────────────────────────────────────────────────────────────
# 5. COMPUTE AREA STATISTICS
# ─────────────────────────────────────────────────────────────────────────────

cat("\nComputing area statistics...\n")

inside_areas <- priority_proj |>
  mutate(inside_area_km2 = as.numeric(st_area(geom)) / 1e6) |>
  st_drop_geometry() |>
  select(poly_id, pais, tier, inside_area_km2)

# Build summary table
summary_list <- list()
for (dist_km_str in names(buffer_results)) {
  buf <- buffer_results[[dist_km_str]] |>
    st_drop_geometry() |>
    select(poly_id, buffer_area_km2) |>
    rename_with(~ paste0("buffer_", dist_km_str, "km_area_km2"), "buffer_area_km2")
  
  if (length(summary_list) == 0) {
    summary_list <- inside_areas |> left_join(buf, by = "poly_id")
  } else {
    summary_list <- summary_list |> left_join(buf, by = "poly_id")
  }
}

spatial_summary <- summary_list
write_csv(spatial_summary, file.path(OUTPUT_DIR, "spatial_summary.csv"))
cat("  ✓ Spatial summary saved\n")

# ─────────────────────────────────────────────────────────────────────────────
# 6. EXPORT AS SHAPEFILES + ZIP FOR GEE UPLOAD
# ─────────────────────────────────────────────────────────────────────────────
# GEE Asset Manager accepts: .shp (zipped with .shx, .dbf, .prj) or GeoTIFF.
# It does NOT accept GeoJSON.
#
# IMPORTANT: Shapefiles truncate column names to 10 characters and text
# fields to 254 characters. We use short column names to avoid issues.
# ─────────────────────────────────────────────────────────────────────────────

cat("\nExporting shapefiles for GEE...\n")

# Helper function: write shapefile, then zip all component files into one .zip
write_and_zip <- function(sf_obj, layer_name, output_dir) {
  
  # Make sure output_dir exists and get its absolute path
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  output_dir_abs <- normalizePath(output_dir, mustWork = TRUE)
  
  # Create a temporary subdirectory for the shapefile components
  shp_dir <- file.path(output_dir_abs, layer_name)
  dir.create(shp_dir, recursive = TRUE, showWarnings = FALSE)
  
  shp_path <- file.path(shp_dir, paste0(layer_name, ".shp"))
  
  # Write the shapefile (creates .shp, .shx, .dbf, .prj files)
  st_write(sf_obj, shp_path, delete_dsn = TRUE, quiet = TRUE)
  
  # List all component files (.shp, .shx, .dbf, .prj, possibly .cpg)
  shp_files <- list.files(shp_dir, pattern = paste0("^", layer_name, "\\."),
                          full.names = FALSE)  # basenames only
  
  if (length(shp_files) == 0) {
    warning("No shapefile components found for ", layer_name)
    return(NULL)
  }
  
  # Zip path (absolute)
  zip_path <- file.path(output_dir_abs, paste0(layer_name, ".zip"))
  
  # Remove old zip if exists
  if (file.exists(zip_path)) file.remove(zip_path)
  
  # Change to the shapefile directory so zip contains flat files (no folders)
  # GEE expects .shp, .shx, .dbf, .prj at the root of the zip, not nested
  old_wd <- setwd(shp_dir)
  on.exit(setwd(old_wd), add = TRUE)  # always restore working directory
  
  zip(zipfile = zip_path, files = shp_files)
  
  setwd(old_wd)
  on.exit(NULL)  # clear the on.exit since we already restored
  
  # Clean up the temporary shapefile directory
  unlink(shp_dir, recursive = TRUE)
  
  # Verify the zip was created
  if (file.exists(zip_path)) {
    cat(sprintf("  ✓ %s.zip (%.1f KB)\n", layer_name,
                file.info(zip_path)$size / 1024))
  } else {
    cat(sprintf("  ✗ %s.zip FAILED — file not created\n", layer_name))
  }
  
  return(zip_path)
}

# ── Export inside polygons ────────────────────────────────────────────────────

inside_export <- priority_proj |>
  # Use short column names (shapefile 10-char limit)
  select(poly_id, pais, tier) |>
  st_transform(4326)  # GEE expects WGS84

write_and_zip(inside_export, "nci_inside", OUTPUT_DIR)

# ── Export buffer donuts ──────────────────────────────────────────────────────

for (dist_km_str in names(buffer_results)) {
  buf_export <- buffer_results[[dist_km_str]] |>
    select(poly_id, pais, tier, buffer_km, buf_km2 = buffer_area_km2) |>
    st_transform(4326)

  layer_name <- sprintf("nci_buf_%02dkm", as.integer(dist_km_str))
  write_and_zip(buf_export, layer_name, OUTPUT_DIR)
}

# ─────────────────────────────────────────────────────────────────────────────
# 7. SUMMARY REPORT
# ─────────────────────────────────────────────────────────────────────────────

cat("\n")
cat("═══════════════════════════════════════════════════════════════════\n")
cat("  SPATIAL PREPARATION COMPLETE\n")
cat("═══════════════════════════════════════════════════════════════════\n\n")

cat("Files created in:", OUTPUT_DIR, "\n")
cat("  nci_inside.zip       — PA interiors (zipped shapefile for GEE)\n")
cat("  nci_buf_05km.zip     — 5 km donut buffers\n")
cat("  nci_buf_10km.zip     — 10 km donut buffers\n")
cat("  nci_buf_25km.zip     — 25 km donut buffers\n")
cat("  spatial_summary.csv  — area statistics\n\n")

cat("HOW TO UPLOAD TO GOOGLE EARTH ENGINE:\n")
cat("  1. Open the GEE Code Editor: https://code.earthengine.google.com\n")
cat("  2. In the left panel, click the 'Assets' tab\n")
cat("  3. Click 'New' → 'Shape files'\n")
cat("  4. Click 'SELECT' and choose nci_inside.zip\n")
cat("     → GEE will detect the .shp, .shx, .dbf, .prj inside the zip\n")
cat("  5. Under 'Asset ID', name it: nci_inside\n")
cat("     → Full path will be: projects/YOUR_PROJECT/assets/nci_inside\n")
cat("  6. Click 'UPLOAD' and wait for the ingestion to complete\n")
cat("     → Check the 'Tasks' tab for progress (usually < 1 minute)\n")
cat("  7. Repeat for nci_buf_10km.zip (name it: nci_buf_10km)\n")
cat("  8. Update the asset paths in 03_gee_disturbance_extraction.js\n\n")

cat("THEN:\n")
cat("  1. Paste 03_gee_disturbance_extraction.js into the GEE Code Editor\n")
cat("  2. Update lines 17-18 with your asset paths, e.g.:\n")
cat("     var insideAreas = ee.FeatureCollection(\n")
cat("       'projects/YOUR_PROJECT/assets/nci_inside');\n")
cat("  3. Click Run → go to Tasks tab → click Run for each export\n")
cat("  4. Download CSVs from Google Drive when tasks finish\n")
cat("  5. Run 04_threat_analysis.R\n\n")

# Print spatial summary
cat("Area summary (km²):\n")
print(spatial_summary, n = Inf)
