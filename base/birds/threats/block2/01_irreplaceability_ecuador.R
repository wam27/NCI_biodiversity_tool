# ============================================================================
# NCI THREAT ANALYSIS — STEP 01: IRREPLACEABILITY & SPATIAL PREPARATION
# ============================================================================
# Computes the irreplaceability axis of the priority classification for all
# NCI conservation areas in Ecuador, prepares spatial data for GEE extraction,
# and flags coastal areas unsuitable for tree cover loss analysis.
#
# The vulnerability axis (Hansen loss rates, fire density) will be computed
# in Step 04 after GEE data is returned.
#
# Irreplaceability components (z-scored within Ecuador):
#   1. Weighted IUCN threat score: CR×4 + EN×3 + VU×2 (Butchart et al. 2004)
#   2. Confirmed endemic species count
#   3. Weighted endemism: Σ(1/range_area_km²)
#   4. Range-restricted species count (range < 50,000 km²)
#
# References:
#   Margules & Pressey 2000, Nature 405: 243–253
#   Brooks et al. 2006, Science 313: 58–61
#   Butchart et al. 2004, PLoS Biology 2(12): e383
#
# Author:   Wilderson Medina PhD / NCI Biodiversity Assessment
# Date:     April 2026
# ============================================================================

library(tidyverse)
library(sf)
library(readxl)

sf::sf_use_s2(FALSE)

# ─────────────────────────────────────────────────────────────────────────────
# 1. CONFIGURATION — ADJUST PATHS TO YOUR SETUP
# ─────────────────────────────────────────────────────────────────────────────

# Species stats files (from your POINTS_MULTI / RANGES_MULTI processing)
OCC_STATS_XLSX   <- "Z:/NCI_2026/NCI_species_occ2_pa2.xlsx"
RANGE_STATS_XLSX <- "Z:/NCI_2026/NCI_species_ranges2_pa2.xlsx"

# NCI PA shapefile
PA_SHAPEFILE <- "Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp"

# WDPA shapefile (needed for buffer masking in Step 02)
WDPA_SHAPEFILE <- "Data/Protected_Areas/WDPA/WDPA_MCEPB.shp"

# Country to analyze
TARGET_COUNTRY <- "Ecuador"

# Output directory
OUTPUT_DIR <- "Data/Threat_Analysis/Ecuador"
dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)

# Minimum area for deforestation analysis (hectares)
# Below this, 30m pixels are too few for reliable rate estimates
MIN_AREA_HA <- 100

# Coastal flagging threshold
# Areas with centroid below this elevation (m) AND within this distance
# of the coast will be flagged. Final elevation check happens in GEE (Step 03).
COAST_BUFFER_KM <- 5


# ─────────────────────────────────────────────────────────────────────────────
# 2. LOAD SPECIES STATISTICS
# ─────────────────────────────────────────────────────────────────────────────

cat("Loading species statistics...\n")

# Occurrence-based stats (primary source — confirmed species)
spp_occ <- read_excel(OCC_STATS_XLSX) |>
  filter(layer == "pa") |>
  mutate(poly_id = as.integer(poly_id))

cat(sprintf("  Occurrence data: %d PAs with species stats\n", nrow(spp_occ)))

# Range-based stats (supplementary — for weighted endemism and range-restricted)
spp_range <- read_excel(RANGE_STATS_XLSX) |>
  filter(layer == "pa") |>
  mutate(poly_id = as.integer(poly_id))

cat(sprintf("  Range data: %d PAs with species stats\n", nrow(spp_range)))


# ─────────────────────────────────────────────────────────────────────────────
# 3. LOAD SPATIAL DATA
# ─────────────────────────────────────────────────────────────────────────────

cat("\nLoading spatial data...\n")

normalize_names <- function(x) {
  stringi::stri_trans_general(x, "Latin-ASCII") |> trimws()
}

pa_sf <- st_read(PA_SHAPEFILE, quiet = TRUE) |>
  janitor::clean_names() |>
  st_zm(drop = TRUE) |>
  st_make_valid()

# Assign ca_id (must match the order used in RANGES_MULTI / POINTS_MULTI)
pa_sf$ca_id <- seq_len(nrow(pa_sf))

# Normalize key columns
pa_sf <- pa_sf |>
  mutate(
    nombre_1  = normalize_names(nombre_1),
    pais      = normalize_names(pais),
    ecosistema = normalize_names(ecosistema)
  )

cat(sprintf("  Total NCI areas: %d\n", nrow(pa_sf)))
cat(sprintf("  Ecuador areas:   %d\n", sum(pa_sf$pais == TARGET_COUNTRY)))


# ─────────────────────────────────────────────────────────────────────────────
# 4. FILTER TO ECUADOR
# ─────────────────────────────────────────────────────────────────────────────

cat(sprintf("\nFiltering to %s...\n", TARGET_COUNTRY))

ec_sf <- pa_sf |> filter(pais == TARGET_COUNTRY)

# Join occurrence stats
ec_occ <- spp_occ |>
  filter(poly_id %in% ec_sf$ca_id) |>
  select(poly_id,
         n_species_occ     = n_species,
         n_threatened_occ  = n_threatened,
         n_endemic_occ     = n_endemic,
         endemic_spp_occ   = endemic_spp,
         rr_spp_occ        = rr_spp,
         threat_score_occ  = threat_score,
         weighted_endemism_occ = weighted_endemism,
         pct_threatened_occ = pct_threatened,
         biodiv_surplus_occ = biodiv_surplus_std)

# Join range stats
ec_range <- spp_range |>
  filter(poly_id %in% ec_sf$ca_id) |>
  select(poly_id,
         n_species_range     = n_species,
         n_threatened_range  = n_threatened,
         n_endemic_range     = n_endemic,
         endemic_spp_range   = endemic_spp,
         rr_spp_range        = rr_spp,
         threat_score_range  = threat_score,
         weighted_endemism_range = weighted_endemism,
         pct_threatened_range = pct_threatened,
         biodiv_surplus_range = biodiv_surplus_std)

# Merge into spatial data
ec_sf <- ec_sf |>
  left_join(ec_occ, by = c("ca_id" = "poly_id")) |>
  left_join(ec_range, by = c("ca_id" = "poly_id"))

cat(sprintf("  %d areas with occurrence data\n", sum(!is.na(ec_sf$n_species_occ))))
cat(sprintf("  %d areas with range data\n", sum(!is.na(ec_sf$n_species_range))))


# ─────────────────────────────────────────────────────────────────────────────
# 5. FLAG COASTAL AREAS
# ─────────────────────────────────────────────────────────────────────────────
# Preliminary flag based on proximity to coastline. Final check using SRTM
# elevation will happen in GEE (Step 03). Areas flagged here will be excluded
# from Hansen tree cover loss analysis but retained for biodiversity metrics.

cat("\nFlagging coastal areas...\n")

# Get Ecuador country boundary for coastline reference
# We approximate the coastline as the western boundary of the country
ec_centroids <- st_centroid(ec_sf)
ec_coords <- st_coordinates(ec_centroids)

# Simple heuristic: areas with centroid longitude west of -79.5° AND
# centroid elevation likely near sea level (latitude between -3.5° and 1.5°,
# longitude west of -79.5°) are candidate coastal areas.
# This is a rough filter — GEE will do the proper elevation check.
ec_sf <- ec_sf |>
  mutate(
    centroid_lon = ec_coords[, 1],
    centroid_lat = ec_coords[, 2],
    # Flag very small areas
    below_min_area = area_ha < MIN_AREA_HA,
    # Coastal flag — preliminary, conservative
    # Areas on the western coastal plain of Ecuador
    coastal_flag = centroid_lon < -79.5 & centroid_lat > -3.5 & centroid_lat < 1.5
  )

n_coastal <- sum(ec_sf$coastal_flag, na.rm = TRUE)
n_small   <- sum(ec_sf$below_min_area, na.rm = TRUE)

cat(sprintf("  %d areas flagged as potentially coastal (preliminary)\n", n_coastal))
cat(sprintf("  %d areas below minimum area threshold (%d ha)\n", n_small, MIN_AREA_HA))
cat("  → Coastal flagging will be refined in Step 03 using SRTM elevation\n")


# ─────────────────────────────────────────────────────────────────────────────
# 6. COMPUTE IRREPLACEABILITY INDEX
# ─────────────────────────────────────────────────────────────────────────────
# Four components, z-scored within Ecuador, then averaged.
# Uses occurrence data as primary source.
# Falls back to range data for weighted_endemism if occurrence values are NA.
#
# Reference: Margules & Pressey 2000; Brooks et al. 2006

cat("\nComputing irreplaceability index...\n")

# Z-score function (handles NAs and zero-variance)
z_score <- function(x) {
  x_clean <- x[is.finite(x)]
  if (length(x_clean) < 2) return(rep(0, length(x)))
  mu <- mean(x_clean, na.rm = TRUE)
  sd_val <- sd(x_clean, na.rm = TRUE)
  if (sd_val == 0) return(rep(0, length(x)))
  (x - mu) / sd_val
}

ec_sf <- ec_sf |>
  mutate(
    # Use occurrence as primary, range as fallback for weighted endemism
    we_combined = coalesce(weighted_endemism_occ, weighted_endemism_range),

    # Z-score each component within Ecuador
    z_threat_score = z_score(threat_score_occ),
    z_endemic      = z_score(endemic_spp_occ),
    z_weighted_end = z_score(we_combined),
    z_rr_spp       = z_score(rr_spp_occ),

    # Irreplaceability = mean of four z-scored components
    irreplaceability = rowMeans(
      cbind(z_threat_score, z_endemic, z_weighted_end, z_rr_spp),
      na.rm = TRUE
    )
  )

# Rank within Ecuador (1 = most irreplaceable)
ec_sf <- ec_sf |>
  mutate(irrep_rank = rank(-irreplaceability, ties.method = "min"))


# ─────────────────────────────────────────────────────────────────────────────
# 7. DISPLAY RESULTS
# ─────────────────────────────────────────────────────────────────────────────

cat("\n")
cat("================================================================\n")
cat("  ECUADOR NCI AREAS — IRREPLACEABILITY RANKING\n")
cat("  (Vulnerability axis will be added after GEE extraction)\n")
cat("================================================================\n\n")

ec_summary <- ec_sf |>
  st_drop_geometry() |>
  select(irrep_rank, nombre_1, ecosistema, tipo_gover, area_sqkm,
         threat_score_occ, endemic_spp_occ, we_combined, rr_spp_occ,
         irreplaceability, coastal_flag, below_min_area) |>
  arrange(irrep_rank)

cat("Top 15 most irreplaceable areas:\n")
cat("────────────────────────────────\n")
print(ec_summary |> slice_head(n = 15), n = 15, width = 120)

cat(sprintf("\n\nTotal areas:            %d\n", nrow(ec_sf)))
cat(sprintf("Areas with occ data:    %d\n", sum(!is.na(ec_sf$n_species_occ))))
cat(sprintf("Coastal flagged:        %d\n", sum(ec_sf$coastal_flag, na.rm = TRUE)))
cat(sprintf("Below min area:         %d\n", sum(ec_sf$below_min_area, na.rm = TRUE)))
cat(sprintf("Suitable for analysis:  %d\n",
            sum(!ec_sf$coastal_flag & !ec_sf$below_min_area, na.rm = TRUE)))


# ─────────────────────────────────────────────────────────────────────────────
# 8. STRATIFICATION SUMMARY
# ─────────────────────────────────────────────────────────────────────────────

cat("\n\nStratification variables available:\n")
cat("──────────────────────────────────\n")

cat("\nGovernance type (tipo_gover):\n")
ec_sf |> st_drop_geometry() |> count(tipo_gover) |> print()

cat("\nManagement category (categoria):\n")
ec_sf |> st_drop_geometry() |> count(categoria) |> print()

cat("\nEcosystem type (ecosistema):\n")
ec_sf |> st_drop_geometry() |> count(ecosistema) |> print()

cat("\nEstablishment year distribution:\n")
ec_sf |>
  st_drop_geometry() |>
  mutate(est_year = as.integer(format(as.Date(fecha), "%Y"))) |>
  count(est_year) |>
  print(n = 30)


# ─────────────────────────────────────────────────────────────────────────────
# 9. EXPORT
# ─────────────────────────────────────────────────────────────────────────────

cat("\nExporting files...\n")

# 9a. CSV — full table for reference
csv_path <- file.path(OUTPUT_DIR, "ec_irreplaceability.csv")
ec_sf |>
  st_drop_geometry() |>
  select(ca_id, nombre_1, pais, tipo_gover, categoria, ecosistema,
         fecha, area_sqkm, area_ha, f_natural,
         n_species_occ, n_threatened_occ, n_endemic_occ,
         threat_score_occ, endemic_spp_occ, we_combined, rr_spp_occ,
         pct_threatened_occ, biodiv_surplus_occ,
         n_species_range, threat_score_range,
         z_threat_score, z_endemic, z_weighted_end, z_rr_spp,
         irreplaceability, irrep_rank,
         coastal_flag, below_min_area,
         centroid_lon, centroid_lat) |>
  arrange(irrep_rank) |>
  write_csv(csv_path)

cat(sprintf("  ✓ %s\n", csv_path))

# 9b. GeoPackage — spatial file with all attributes for Step 02
gpkg_path <- file.path(OUTPUT_DIR, "ec_nci_areas.gpkg")
st_write(ec_sf, gpkg_path, layer = "nci_ecuador",
         delete_dsn = TRUE, quiet = TRUE)
cat(sprintf("  ✓ %s\n", gpkg_path))

# 9c. Shapefile + zip for GEE upload (inside polygons)
# Only include areas suitable for Hansen analysis
ec_gee <- ec_sf |>
  filter(!coastal_flag, !below_min_area) |>
  select(ca_id, nombre_1, pais, tipo_gover, fecha, area_sqkm,
         irreplaceability, irrep_rank)

# Shorten column names for shapefile 10-char limit
ec_gee_short <- ec_gee |>
  rename(
    name   = nombre_1,
    gov    = tipo_gover,
    area   = area_sqkm,
    irrep  = irreplaceability,
    rank   = irrep_rank
  )

# Write shapefile and zip
shp_dir <- file.path(OUTPUT_DIR, "nci_inside")
dir.create(shp_dir, recursive = TRUE, showWarnings = FALSE)
shp_path <- file.path(shp_dir, "nci_inside.shp")
st_write(ec_gee_short, shp_path, delete_dsn = TRUE, quiet = TRUE)

# Zip for GEE upload
shp_files <- list.files(shp_dir, pattern = "^nci_inside\\.",
                        full.names = FALSE)
zip_path <- file.path(OUTPUT_DIR, "nci_inside.zip")
if (file.exists(zip_path)) file.remove(zip_path)

old_wd <- setwd(shp_dir)
on.exit(setwd(old_wd), add = TRUE)
zip(zipfile = normalizePath(file.path("..", "nci_inside.zip"),
                            mustWork = FALSE),
    files = shp_files)
setwd(old_wd)
on.exit(NULL)

# Clean up loose shapefile directory
unlink(shp_dir, recursive = TRUE)

if (file.exists(zip_path)) {
  cat(sprintf("  ✓ %s (%.1f KB)\n", zip_path, file.info(zip_path)$size / 1024))
} else {
  cat(sprintf("  ✗ %s — zip failed, check manually\n", zip_path))
}

# ─────────────────────────────────────────────────────────────────────────────
# 10. SUMMARY FOR NEXT STEPS
# ─────────────────────────────────────────────────────────────────────────────

n_analysis <- sum(!ec_sf$coastal_flag & !ec_sf$below_min_area, na.rm = TRUE)

cat("\n")
cat("================================================================\n")
cat("  STEP 01 COMPLETE\n")
cat("================================================================\n\n")
cat(sprintf("  Ecuador NCI areas:      %d\n", nrow(ec_sf)))
cat(sprintf("  Suitable for analysis:  %d\n", n_analysis))
cat(sprintf("  Coastal (excluded):     %d\n", sum(ec_sf$coastal_flag, na.rm = TRUE)))
cat(sprintf("  Too small (excluded):   %d\n", sum(ec_sf$below_min_area, na.rm = TRUE)))
cat("\nFiles created:\n")
cat(sprintf("  %s  — full stats table\n", csv_path))
cat(sprintf("  %s  — spatial file for Step 02\n", gpkg_path))
cat(sprintf("  %s  — zipped shapefile for GEE upload\n", zip_path))
cat("\nNEXT STEP:\n")
cat("  Run Step 02 to generate buffer zones and random sample points\n")
cat("  for propensity score matching.\n")



# ─────────────────────────────────────────────────────────────────────────────
# 11. CORRECTIONS
# ─────────────────────────────────────────────────────────────────────────────

# Fix 1: Correct the coastal flag — remove the 3 misclassified foothill areas
ec_sf <- ec_sf |>
  mutate(
    coastal_flag = case_when(
      nombre_1 %in% c("ACMUS EL GUABO", "ACMUS CHILLA", "ACMUS PASAJE") ~ FALSE,
      TRUE ~ coastal_flag
    )
  )

# Fix 2: Add data quality flag
ec_sf <- ec_sf |>
  mutate(
    n_components = rowSums(!is.na(cbind(
      z_threat_score, z_endemic, z_weighted_end, z_rr_spp
    ))),
    data_quality = ifelse(n_components >= 3, "complete", "range_only")
  )

# Fix 3: Recompute rank — complete data areas ranked first, range-only ranked separately
ec_sf <- ec_sf |>
  group_by(data_quality) |>
  mutate(irrep_rank = rank(-irreplaceability, ties.method = "min")) |>
  ungroup()

# Verify fixes
cat("Coastal flagged (corrected):", sum(ec_sf$coastal_flag), "\n")
cat("Suitable for analysis:", sum(!ec_sf$coastal_flag & !ec_sf$below_min_area), "\n")
cat("Data quality:\n")
table(ec_sf$data_quality)

# Re-export corrected CSV
ec_sf |>
  st_drop_geometry() |>
  select(ca_id, nombre_1, pais, tipo_gover, categoria, ecosistema,
         fecha, area_sqkm, area_ha,
         n_species_occ, threat_score_occ, endemic_spp_occ, 
         we_combined, rr_spp_occ,
         irreplaceability, irrep_rank, data_quality,
         coastal_flag, below_min_area) |>
  arrange(data_quality, irrep_rank) |>
  write_csv("Data/Threat_Analysis/Ecuador/ec_irreplaceability.csv")

cat("\nTop 10 irreplaceable areas (complete data only):\n")
ec_sf |>
  st_drop_geometry() |>
  filter(data_quality == "complete") |>
  select(irrep_rank, nombre_1, threat_score_occ, endemic_spp_occ,
         rr_spp_occ, irreplaceability) |>
  arrange(irrep_rank) |>
  slice_head(n = 10) |>
  as.data.frame() |>
  print()

#############################################################################

# Fix: use range-based values for metrics that require range_area_km2
ec_sf <- ec_sf |>
  mutate(
    # Weighted endemism — always from ranges (requires range_area_km2)
    we_fixed = weighted_endemism_range,
    # Range-restricted spp — always from ranges (requires range_area_km2)
    rr_fixed = rr_spp_range,
    
    # Re-z-score with corrected values
    z_threat_score = z_score(threat_score_occ),
    z_endemic      = z_score(endemic_spp_occ),
    z_weighted_end = z_score(we_fixed),
    z_rr_spp       = z_score(rr_fixed),
    
    # Recompute irreplaceability
    irreplaceability = rowMeans(
      cbind(z_threat_score, z_endemic, z_weighted_end, z_rr_spp),
      na.rm = TRUE
    )
  ) |>
  group_by(data_quality) |>
  mutate(irrep_rank = rank(-irreplaceability, ties.method = "min")) |>
  ungroup()

# Verify the fix — we_fixed and rr_fixed should now be non-zero
cat("Weighted endemism (range-based) — non-zero count:", 
    sum(ec_sf$we_fixed > 0, na.rm = TRUE), "of", nrow(ec_sf), "\n")
cat("Range-restricted spp (range-based) — non-zero count:", 
    sum(ec_sf$rr_fixed > 0, na.rm = TRUE), "of", nrow(ec_sf), "\n")

# New top 10
cat("\nCorrected Top 10 (complete data, all 4 components active):\n")
ec_sf |>
  st_drop_geometry() |>
  filter(data_quality == "complete") |>
  select(irrep_rank, nombre_1, threat_score_occ, endemic_spp_occ,
         rr_fixed, we_fixed, irreplaceability) |>
  arrange(irrep_rank) |>
  slice_head(n = 10) |>
  as.data.frame() |>
  print()


####################################################################
# Re-export corrected CSV
ec_sf |>
  st_drop_geometry() |>
  select(ca_id, nombre_1, pais, tipo_gover, categoria, ecosistema,
         fecha, area_sqkm, area_ha,
         n_species_occ, threat_score_occ, endemic_spp_occ,
         we_fixed, rr_fixed,
         irreplaceability, irrep_rank, data_quality,
         coastal_flag, below_min_area) |>
  arrange(data_quality, irrep_rank) |>
  write_csv("Data/Threat_Analysis/Ecuador/ec_irreplaceability.csv")

# Re-export corrected GeoPackage for Step 02
st_write(ec_sf, "Data/Threat_Analysis/Ecuador/ec_nci_areas.gpkg",
         layer = "nci_ecuador", delete_dsn = TRUE, quiet = TRUE)

cat("Corrected files exported.\n")
cat(sprintf("  98 areas suitable for analysis\n"))
cat(sprintf("  91 with complete data, 13 range-only\n"))
