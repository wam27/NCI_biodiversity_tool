# ============================================================================
# NCI THREAT ANALYSIS — STEP 01b: AOH-BASED PRIORITIZATION
# ============================================================================
# Selects priority conservation areas across the full NCI network (5 countries,
# 185 areas) for threat analysis. Selection is based on cumulative Area of
# Habitat (AOH) for range-restricted bird species, stratified by elevation.
#
# Two prioritization metrics computed for comparison:
#   1. Cumulative AOH for range-restricted species (Section 10, Report No. 02)
#      — single biological signal, directly from approved methodology
#   2. Multi-source weighted irreplaceability index
#      — composite of threat score, endemism, range rarity, range-restricted
#
# Primary selection uses Method 1 (AOH). Method 2 is reported for comparison.
#
# Workflow:
#   - Compute mean and max cumulative AOH per NCI area
#   - Compute mean elevation per NCI area
#   - Stratify into low (<1000 m), mid (1000-2500 m), high (>2500 m)
#   - Rank by AOH within each elevation band
#   - Select top 10 per band (30 total)
#
# References:
#   Huang et al. 2021, Global Ecology and Biogeography — AOH maps
#   Lumbierres et al. 2022, Global Ecology and Biogeography — AOH refinement
#   NCI Biodiversity Assessment Report No. 02, Section 10 (April 2026)
#
# Author:   Wilderson Medina PhD / NCI Biodiversity Assessment
# Date:     May 2026
# ============================================================================

library(tidyverse)
library(sf)
library(terra)
library(readxl)

# Check for geodata package — needed for elevation extraction
if (!requireNamespace("geodata", quietly = TRUE)) {
  message("Installing geodata package for elevation extraction...")
  install.packages("geodata")
}
library(geodata)

sf::sf_use_s2(FALSE)

# ─────────────────────────────────────────────────────────────────────────────
# 1. CONFIGURATION
# ─────────────────────────────────────────────────────────────────────────────

# Inputs
AOH_RASTER     <- "Data/AOHs/Huang_2021/AOH_50k_v2_5km.tif"
OCC_STATS_XLSX <- "NCI_species_occ2_pa2.xlsx"
RANGE_STATS_XLSX <- "NCI_species_ranges2_pa2.xlsx"
PA_SHAPEFILE   <- "Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp"

# Output
OUTPUT_DIR <- "Data/Threat_Analysis/Priority_Areas"
dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)

# Elevation breakpoints (meters)
ELEV_LOW_MAX  <- 1000   # <1000 m = low
ELEV_MID_MAX  <- 2500   # 1000-2500 m = mid, >2500 m = high

# Number of areas to select per elevation band
N_PER_BAND <- 10

# Minimum area threshold (hectares) — below this, AOH and elevation estimates
# are based on too few pixels to be reliable
MIN_AREA_HA <- 100

# ─────────────────────────────────────────────────────────────────────────────
# 2. HELPERS
# ─────────────────────────────────────────────────────────────────────────────

normalize_names <- function(x) {
  stringi::stri_trans_general(x, "Latin-ASCII") |> trimws()
}

z_score <- function(x) {
  x_clean <- x[is.finite(x)]
  if (length(x_clean) < 2) return(rep(0, length(x)))
  mu <- mean(x_clean, na.rm = TRUE)
  sd_val <- sd(x_clean, na.rm = TRUE)
  if (sd_val == 0) return(rep(0, length(x)))
  (x - mu) / sd_val
}

# ─────────────────────────────────────────────────────────────────────────────
# 3. LOAD SPATIAL AND SPECIES DATA
# ─────────────────────────────────────────────────────────────────────────────

cat("Loading spatial data...\n")

pa_sf <- st_read(PA_SHAPEFILE, quiet = TRUE) |>
  janitor::clean_names() |>
  st_zm(drop = TRUE) |>
  st_make_valid()

pa_sf$ca_id <- seq_len(nrow(pa_sf))

pa_sf <- pa_sf |>
  mutate(
    nombre_1   = normalize_names(nombre_1),
    pais       = normalize_names(pais),
    ecosistema = normalize_names(ecosistema)
  )

cat(sprintf("  Total NCI areas: %d across 5 countries\n", nrow(pa_sf)))
cat("  Per country:\n")
print(table(pa_sf$pais))

cat("\nLoading cumulative AOH raster...\n")
aoh_rast <- terra::rast(AOH_RASTER)
cat(sprintf("  Resolution: %s\n", paste(res(aoh_rast), collapse = " x ")))
cat(sprintf("  CRS: %s\n", crs(aoh_rast, describe = TRUE)$name))
cat(sprintf("  Extent: %s\n", paste(round(ext(aoh_rast)[1:4], 2), collapse = " ")))

cat("\nLoading species statistics...\n")
spp_occ <- read_excel(OCC_STATS_XLSX) |>
  filter(layer == "pa") |>
  mutate(poly_id = as.integer(poly_id))

spp_range <- read_excel(RANGE_STATS_XLSX) |>
  filter(layer == "pa") |>
  mutate(poly_id = as.integer(poly_id))

cat(sprintf("  Occurrence: %d PAs | Range: %d PAs\n",
            nrow(spp_occ), nrow(spp_range)))

# ─────────────────────────────────────────────────────────────────────────────
# 4. EXTRACT CUMULATIVE AOH PER NCI AREA
# ─────────────────────────────────────────────────────────────────────────────
# For each NCI polygon, extract all overlapping pixel values from the
# cumulative AOH raster. Compute mean (smooth signal) and max (peak hotspot).

cat("\nExtracting cumulative AOH per NCI area...\n")

# Convert sf to SpatVector for terra
pa_vect <- terra::vect(pa_sf)

# Reproject NCI polygons to match AOH raster CRS if needed
if (!terra::same.crs(pa_vect, aoh_rast)) {
  cat("  Reprojecting NCI polygons to AOH CRS...\n")
  pa_vect <- terra::project(pa_vect, terra::crs(aoh_rast))
}

# Extract with summary functions
aoh_mean <- terra::extract(aoh_rast, pa_vect, fun = mean, na.rm = TRUE)
aoh_max  <- terra::extract(aoh_rast, pa_vect, fun = max, na.rm = TRUE)

# Build attribute table
pa_sf$aoh_mean <- aoh_mean[, 2]
pa_sf$aoh_max  <- aoh_max[, 2]

cat(sprintf("  Mean AOH range: %.1f to %.1f species/pixel\n",
            min(pa_sf$aoh_mean, na.rm = TRUE),
            max(pa_sf$aoh_mean, na.rm = TRUE)))
cat(sprintf("  Max AOH range:  %.1f to %.1f species/pixel\n",
            min(pa_sf$aoh_max, na.rm = TRUE),
            max(pa_sf$aoh_max, na.rm = TRUE)))

# ─────────────────────────────────────────────────────────────────────────────
# 5. EXTRACT MEAN ELEVATION PER NCI AREA
# ─────────────────────────────────────────────────────────────────────────────

cat("\nDownloading global elevation raster (~5 km, 10 MB)...\n")

# 2.5 arc-min = ~5km resolution (matches AOH)
elev_global <- geodata::elevation_global(res = 2.5, path = tempdir())

cat("  Extracting mean elevation per NCI area...\n")

# Reproject if needed
if (!terra::same.crs(pa_vect, elev_global)) {
  pa_vect_elev <- terra::project(pa_vect, terra::crs(elev_global))
} else {
  pa_vect_elev <- pa_vect
}

elev_mean <- terra::extract(elev_global, pa_vect_elev, fun = mean, na.rm = TRUE)
pa_sf$mean_elev <- elev_mean[, 2]

cat(sprintf("  Elevation range: %.0f to %.0f m\n",
            min(pa_sf$mean_elev, na.rm = TRUE),
            max(pa_sf$mean_elev, na.rm = TRUE)))

# ─────────────────────────────────────────────────────────────────────────────
# 6. ASSIGN ELEVATION BANDS
# ─────────────────────────────────────────────────────────────────────────────

pa_sf <- pa_sf |>
  mutate(
    elev_band = case_when(
      is.na(mean_elev)              ~ NA_character_,
      mean_elev < ELEV_LOW_MAX      ~ "low",
      mean_elev < ELEV_MID_MAX      ~ "mid",
      TRUE                          ~ "high"
    ),
    elev_band = factor(elev_band, levels = c("low", "mid", "high"))
  )

cat("\nElevation band distribution:\n")
elev_band_summary <- pa_sf |>
  st_drop_geometry() |>
  count(pais, elev_band) |>
  pivot_wider(names_from = elev_band, values_from = n, values_fill = 0)
print(as.data.frame(elev_band_summary))

# ─────────────────────────────────────────────────────────────────────────────
# 7. JOIN SPECIES STATISTICS AND COMPUTE WEIGHTED INDEX (for comparison)
# ─────────────────────────────────────────────────────────────────────────────

cat("\nComputing weighted irreplaceability index (for comparison)...\n")

# Occurrence-based: threat score, endemic count
pa_sf <- pa_sf |>
  left_join(
    spp_occ |>
      select(poly_id,
             threat_score_occ = threat_score,
             endemic_spp_occ  = endemic_spp,
             n_species_occ    = n_species),
    by = c("ca_id" = "poly_id")
  ) |>
  # Range-based: weighted endemism, range-restricted (require range sizes)
  left_join(
    spp_range |>
      select(poly_id,
             weighted_endemism_range = weighted_endemism,
             rr_spp_range            = rr_spp,
             n_species_range         = n_species),
    by = c("ca_id" = "poly_id")
  ) |>
  mutate(
    # Z-score globally across the full MCEPB network (not per country)
    z_threat_score = z_score(threat_score_occ),
    z_endemic      = z_score(endemic_spp_occ),
    z_weighted_end = z_score(weighted_endemism_range),
    z_rr_spp       = z_score(rr_spp_range),

    n_components = rowSums(!is.na(cbind(
      z_threat_score, z_endemic, z_weighted_end, z_rr_spp
    ))),
    data_quality = ifelse(n_components >= 3, "complete", "range_only"),

    weighted_index = rowMeans(
      cbind(z_threat_score, z_endemic, z_weighted_end, z_rr_spp),
      na.rm = TRUE
    )
  )

# ─────────────────────────────────────────────────────────────────────────────
# 8. FILTER OUT INVALID AREAS
# ─────────────────────────────────────────────────────────────────────────────

# Areas with valid AOH data, area above threshold, and known elevation band
pa_valid <- pa_sf |>
  filter(
    !is.na(aoh_mean),
    !is.na(elev_band),
    hectareas >= MIN_AREA_HA
  )

cat(sprintf("\nValid areas for ranking: %d of %d\n",
            nrow(pa_valid), nrow(pa_sf)))

# ─────────────────────────────────────────────────────────────────────────────
# 9. RANK AND SELECT TOP AREAS PER ELEVATION BAND
# ─────────────────────────────────────────────────────────────────────────────

cat("\nRanking areas by cumulative AOH within elevation band...\n")

pa_valid <- pa_valid |>
  group_by(elev_band) |>
  mutate(
    aoh_rank      = rank(-aoh_mean, ties.method = "min"),
    aoh_max_rank  = rank(-aoh_max,  ties.method = "min"),
    weighted_rank = rank(-weighted_index, ties.method = "min")
  ) |>
  ungroup()

# Select top N per band
selected <- pa_valid |>
  group_by(elev_band) |>
  arrange(aoh_rank, .by_group = TRUE) |>
  slice_head(n = N_PER_BAND) |>
  ungroup() |>
  mutate(selected = TRUE)

# Flag selection in full table
pa_valid <- pa_valid |>
  mutate(selected = ca_id %in% selected$ca_id)

cat(sprintf("\nSelected %d areas across %d elevation bands:\n",
            nrow(selected), length(unique(selected$elev_band))))

# ─────────────────────────────────────────────────────────────────────────────
# 10. DISPLAY RESULTS
# ─────────────────────────────────────────────────────────────────────────────

# Fixed display function — uses local variable binding correctly
display_band <- function(band_label) {
  cat(sprintf("\n--- %s elevation band ---\n", toupper(band_label)))
  band_label_local <- band_label  # capture in local scope
  
  result <- selected |>
    st_drop_geometry() |>
    filter(elev_band == band_label_local) |>
    arrange(aoh_rank)
  
  # Adapt column selection to actual column names
  area_col <- intersect(c("area_sqkm", "area_km2", "area_sq_km", "hectareas"),
                        names(result))[1]
  
  cols_to_show <- c("aoh_rank", "nombre_1", "pais", "mean_elev",
                    area_col, "aoh_mean", "aoh_max", "weighted_rank")
  cols_to_show <- intersect(cols_to_show, names(result))
  
  result |>
    select(all_of(cols_to_show)) |>
    as.data.frame() |>
    print()
}

display_band("low")
display_band("mid")
display_band("high")

# ─────────────────────────────────────────────────────────────────────────────
# 11. COMPARE AOH RANKING WITH WEIGHTED INDEX RANKING
# ─────────────────────────────────────────────────────────────────────────────

cat("\n\nComparison of selected areas — AOH rank vs weighted index rank:\n")

comparison <- selected |>
  st_drop_geometry() |>
  arrange(elev_band, aoh_rank) |>
  mutate(
    rank_diff = aoh_rank - weighted_rank,
    agreement = case_when(
      abs(rank_diff) <= 2  ~ "Strong",
      abs(rank_diff) <= 5  ~ "Moderate",
      TRUE                 ~ "Weak"
    )
  ) |>
  select(elev_band, nombre_1, pais, aoh_rank, weighted_rank, agreement)

print(as.data.frame(comparison), row.names = FALSE)

cat(sprintf("\nAgreement summary:\n"))
print(table(comparison$agreement))

# ─────────────────────────────────────────────────────────────────────────────
# 12. EXPORT
# ─────────────────────────────────────────────────────────────────────────────

cat("\nExporting files...\n")

# 12a. Full prioritization table (all areas)
csv_full <- file.path(OUTPUT_DIR, "nci_prioritization_full.csv")
pa_valid |>
  st_drop_geometry() |>
  select(ca_id, nombre_1, pais, ecosistema, tipo_gover, categoria,
         fecha, area_sqkm, area_ha, mean_elev, elev_band,
         aoh_mean, aoh_max, aoh_rank, aoh_max_rank,
         threat_score_occ, endemic_spp_occ,
         weighted_endemism_range, rr_spp_range,
         weighted_index, weighted_rank,
         data_quality, selected) |>
  arrange(elev_band, aoh_rank) |>
  write_csv(csv_full)
cat(sprintf("  ✓ %s\n", csv_full))

# 12b. Selected areas only (for downstream threat analysis)
csv_selected <- file.path(OUTPUT_DIR, "nci_priority_selected.csv")
selected |>
  st_drop_geometry() |>
  select(ca_id, nombre_1, pais, ecosistema, tipo_gover, categoria,
         fecha, area_sqkm, area_ha, mean_elev, elev_band,
         aoh_mean, aoh_max, aoh_rank, weighted_index, weighted_rank) |>
  arrange(elev_band, aoh_rank) |>
  write_csv(csv_selected)
cat(sprintf("  ✓ %s\n", csv_selected))

# 12c. Spatial file of selected areas (for Step 02)
gpkg_path <- file.path(OUTPUT_DIR, "nci_priority_areas.gpkg")
st_write(selected, gpkg_path, layer = "priority_areas",
         delete_dsn = TRUE, quiet = TRUE)
cat(sprintf("  ✓ %s\n", gpkg_path))

# 12d. Shapefile + zip for GEE upload
ec_gee <- selected |>
  select(ca_id, nombre_1, pais, elev_band, mean_elev,
         aoh_mean, aoh_rank) |>
  rename(name = nombre_1, band = elev_band, elev = mean_elev,
         aoh = aoh_mean, rank = aoh_rank)

shp_dir <- file.path(OUTPUT_DIR, "nci_priority")
dir.create(shp_dir, recursive = TRUE, showWarnings = FALSE)
st_write(ec_gee, file.path(shp_dir, "nci_priority.shp"),
         delete_dsn = TRUE, quiet = TRUE)

shp_files <- list.files(shp_dir, pattern = "^nci_priority\\.",
                        full.names = FALSE)
zip_path <- file.path(OUTPUT_DIR, "nci_priority.zip")
if (file.exists(zip_path)) file.remove(zip_path)

old_wd <- setwd(shp_dir)
on.exit(setwd(old_wd), add = TRUE)
zip(zipfile = normalizePath(file.path("..", "nci_priority.zip"),
                            mustWork = FALSE),
    files = shp_files)
setwd(old_wd)
on.exit(NULL)
unlink(shp_dir, recursive = TRUE)

if (file.exists(zip_path)) {
  cat(sprintf("  ✓ %s (%.1f KB)\n", zip_path,
              file.info(zip_path)$size / 1024))
}

# ─────────────────────────────────────────────────────────────────────────────
# 13. SUMMARY
# ─────────────────────────────────────────────────────────────────────────────

cat("\n================================================================\n")
cat("  STEP 01b COMPLETE — PRIORITY AREAS SELECTED\n")
cat("================================================================\n\n")

cat(sprintf("  Total NCI areas evaluated: %d\n", nrow(pa_sf)))
cat(sprintf("  Valid for ranking:         %d\n", nrow(pa_valid)))
cat(sprintf("  Selected for threat analysis: %d\n", nrow(selected)))
cat("\nSelected per elevation band:\n")
print(table(selected$elev_band))
cat("\nSelected per country:\n")
print(table(selected$pais))

cat("\nFiles created:\n")
cat(sprintf("  %s    — full ranking\n", csv_full))
cat(sprintf("  %s   — selected areas\n", csv_selected))
cat(sprintf("  %s  — spatial file for Step 02\n", gpkg_path))
cat(sprintf("  %s  — GEE upload\n", zip_path))

cat("\nNEXT: Step 02 (buffer zones and sample points) will operate\n")
cat("      on these selected priority areas only.\n")
