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
EA_CRS <- "+proj=aea +lat_1=-5 +lat_2=5 +lon_0=-75 +datum=WGS84"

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
  mutate(inside_area_km2 = as.numeric(st_area(geometry)) / 1e6) |>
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
# 6. EXPORT SPATIAL FILES FOR GEE
# ─────────────────────────────────────────────────────────────────────────────

cat("\nExporting spatial files...\n")

# Inside polygons — transform back to WGS84 for GEE
inside_export <- priority_proj |>
  select(poly_id, pais, tier) |>
  st_transform(4326)

st_write(inside_export,
         file.path(OUTPUT_DIR, "threat_inside_polygons.geojson"),
         delete_dsn = TRUE, quiet = TRUE)
cat("  ✓ Inside polygons saved\n")

# Buffer donuts
for (dist_km_str in names(buffer_results)) {
  buf_export <- buffer_results[[dist_km_str]] |>
    st_transform(4326)

  filename <- sprintf("threat_buffer_%02dkm.geojson", as.integer(dist_km_str))
  st_write(buf_export,
           file.path(OUTPUT_DIR, filename),
           delete_dsn = TRUE, quiet = TRUE)
  cat(sprintf("  ✓ %s km buffer donuts saved\n", dist_km_str))
}

# ─────────────────────────────────────────────────────────────────────────────
# 7. SUMMARY REPORT
# ─────────────────────────────────────────────────────────────────────────────

cat("\n")
cat("═══════════════════════════════════════════════════════════════════\n")
cat("  SPATIAL PREPARATION COMPLETE\n")
cat("═══════════════════════════════════════════════════════════════════\n\n")

cat("Files created in:", OUTPUT_DIR, "\n")
cat("  threat_inside_polygons.geojson  — PA interiors for GEE\n")
cat("  threat_buffer_05km.geojson      — 5 km donut buffers\n")
cat("  threat_buffer_10km.geojson      — 10 km donut buffers\n")
cat("  threat_buffer_25km.geojson      — 25 km donut buffers\n")
cat("  spatial_summary.csv             — area statistics\n\n")

cat("NEXT STEPS:\n")
cat("  1. Upload .geojson files as Assets in Google Earth Engine\n")
cat("     → GEE Code Editor → Assets tab → New → Upload shapefile\n")
cat("  2. Run 03_gee_disturbance_extraction.js in the GEE Code Editor\n")
cat("  3. Download results from Google Drive\n")
cat("  4. Run 04_threat_analysis.R to compute protection effectiveness\n\n")

# Print spatial summary
cat("Area summary (km²):\n")
print(spatial_summary, n = Inf)
