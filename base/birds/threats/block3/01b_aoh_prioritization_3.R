# ============================================================================
# NCI THREAT ANALYSIS — STEP 01b: AOH-BASED PRIORITIZATION
# ============================================================================
# Selects priority NCI conservation areas based on cumulative Area of Habitat
# (AOH) for range-restricted bird species, stratified by elevation.
#
# Elevation classification (4 bands):
#   low   — mean < 1000 m, with limited elevation range (compact lowland)
#   mid   — mean 1000–2500 m, compact (single-band montane)
#   high  — mean > 2500 m, compact (upper montane / paramo)
#   multi — elevation range ≥ 1500 m vertical relief (multi-band landscapes
#           that span low/mid/high; e.g. ACUS Zamora Chinchipe, Pastaza)
#
# Multi-band areas span ecological gradients and cannot be honestly placed
# in a single elevation category. They are ranked as their own group.
#
# Two prioritization metrics computed:
#   1. Cumulative AOH for range-restricted species (Section 10, Report No. 02)
#      — primary selection criterion
#   2. Multi-source weighted irreplaceability index (threat score + endemic
#      + weighted endemism + range-restricted count)
#      — reported alongside for comparison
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
AOH_RASTER       <- "Data/AOHs/Huang_2021/AOH_50k_v2_5km.tif"
OCC_STATS_XLSX   <- "NCI_species_occ2_pa2.xlsx"
RANGE_STATS_XLSX <- "NCI_species_ranges2_pa2.xlsx"
PA_SHAPEFILE     <- "Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp"

OUTPUT_DIR <- "Data/Threat_Analysis/Priority_Areas"
dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)

# Elevation classification
ELEV_LOW_MAX        <- 1000   # mean below this = "low" candidate
ELEV_MID_MAX        <- 2500   # mean below this = "mid" candidate
MULTIBAND_THRESHOLD <- 1500   # elevation range above this = "multi" band

# Number of areas to select per band
N_PER_BAND <- 10

# Minimum area threshold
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
# 3. LOAD DATA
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
    ecosistema = normalize_names(ecosistema),
    # Derive area columns from hectareas
    area_ha    = hectareas,
    area_sqkm  = hectareas / 100
  )

cat(sprintf("  Total NCI areas: %d\n", nrow(pa_sf)))
cat("  Per country:\n")
print(table(pa_sf$pais))

cat("\nLoading cumulative AOH raster...\n")
aoh_rast <- terra::rast(AOH_RASTER)
cat(sprintf("  Resolution: %s\n", paste(round(res(aoh_rast), 4), collapse = " x ")))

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

cat("\nExtracting cumulative AOH per NCI area...\n")

pa_vect <- terra::vect(pa_sf)
if (!terra::same.crs(pa_vect, aoh_rast)) {
  pa_vect <- terra::project(pa_vect, terra::crs(aoh_rast))
}

aoh_mean <- terra::extract(aoh_rast, pa_vect, fun = mean, na.rm = TRUE)
aoh_max  <- terra::extract(aoh_rast, pa_vect, fun = max,  na.rm = TRUE)

pa_sf$aoh_mean <- aoh_mean[, 2]
pa_sf$aoh_max  <- aoh_max[, 2]

cat(sprintf("  Mean AOH range: %.1f to %.1f species/pixel\n",
            min(pa_sf$aoh_mean, na.rm = TRUE),
            max(pa_sf$aoh_mean, na.rm = TRUE)))

# ─────────────────────────────────────────────────────────────────────────────
# 5. EXTRACT ELEVATION (mean, min, max, range)
# ─────────────────────────────────────────────────────────────────────────────

cat("\nDownloading global elevation raster (~5 km, 10 MB)...\n")
elev_global <- geodata::elevation_global(res = 2.5, path = tempdir())

cat("  Extracting elevation statistics per NCI area...\n")

if (!terra::same.crs(pa_vect, elev_global)) {
  pa_vect_elev <- terra::project(pa_vect, terra::crs(elev_global))
} else {
  pa_vect_elev <- pa_vect
}

elev_mean <- terra::extract(elev_global, pa_vect_elev, fun = mean, na.rm = TRUE)
elev_min  <- terra::extract(elev_global, pa_vect_elev, fun = min,  na.rm = TRUE)
elev_max  <- terra::extract(elev_global, pa_vect_elev, fun = max,  na.rm = TRUE)

pa_sf$mean_elev <- elev_mean[, 2]
pa_sf$min_elev  <- elev_min[, 2]
pa_sf$max_elev  <- elev_max[, 2]
pa_sf$elev_range <- pa_sf$max_elev - pa_sf$min_elev

cat(sprintf("  Mean elevation range across areas: %.0f to %.0f m\n",
            min(pa_sf$mean_elev, na.rm = TRUE),
            max(pa_sf$mean_elev, na.rm = TRUE)))
cat(sprintf("  Vertical relief range:             %.0f to %.0f m\n",
            min(pa_sf$elev_range, na.rm = TRUE),
            max(pa_sf$elev_range, na.rm = TRUE)))

# ─────────────────────────────────────────────────────────────────────────────
# 6. ASSIGN ELEVATION BANDS (with multi-band detection)
# ─────────────────────────────────────────────────────────────────────────────

pa_sf <- pa_sf |>
  mutate(
    elev_band = case_when(
      is.na(mean_elev) | is.na(elev_range)  ~ NA_character_,
      elev_range >= MULTIBAND_THRESHOLD     ~ "multi",
      mean_elev  <  ELEV_LOW_MAX            ~ "low",
      mean_elev  <  ELEV_MID_MAX            ~ "mid",
      TRUE                                  ~ "high"
    ),
    elev_band = factor(elev_band, levels = c("low", "mid", "high", "multi"))
  )

cat("\nElevation band distribution:\n")
elev_summary <- pa_sf |>
  st_drop_geometry() |>
  count(pais, elev_band) |>
  pivot_wider(names_from = elev_band, values_from = n, values_fill = 0)
print(as.data.frame(elev_summary))

cat("\nMulti-band areas detected (elevation range ≥ %d m):\n", MULTIBAND_THRESHOLD)
pa_sf |>
  st_drop_geometry() |>
  filter(elev_band == "multi") |>
  arrange(desc(elev_range)) |>
  select(nombre_1, pais, min_elev, max_elev, elev_range, area_sqkm) |>
  slice_head(n = 10) |>
  as.data.frame() |>
  print()

# ─────────────────────────────────────────────────────────────────────────────
# 7. JOIN SPECIES STATISTICS AND COMPUTE WEIGHTED INDEX (for comparison)
# ─────────────────────────────────────────────────────────────────────────────

cat("\nComputing weighted irreplaceability index (for comparison)...\n")

pa_sf <- pa_sf |>
  left_join(
    spp_occ |>
      select(poly_id,
             threat_score_occ = threat_score,
             endemic_spp_occ  = endemic_spp,
             n_species_occ    = n_species),
    by = c("ca_id" = "poly_id")
  ) |>
  left_join(
    spp_range |>
      select(poly_id,
             weighted_endemism_range = weighted_endemism,
             rr_spp_range            = rr_spp,
             n_species_range         = n_species),
    by = c("ca_id" = "poly_id")
  ) |>
  mutate(
    # Z-score across the full MCEPB network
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
# 8. FILTER AND RANK
# ─────────────────────────────────────────────────────────────────────────────

pa_valid <- pa_sf |>
  filter(
    !is.na(aoh_mean),
    !is.na(elev_band),
    area_ha >= MIN_AREA_HA
  ) |>
  group_by(elev_band) |>
  mutate(
    aoh_rank      = rank(-aoh_mean, ties.method = "min"),
    aoh_max_rank  = rank(-aoh_max,  ties.method = "min"),
    weighted_rank = rank(-weighted_index, ties.method = "min")
  ) |>
  ungroup()

cat(sprintf("\nValid areas for ranking: %d of %d\n",
            nrow(pa_valid), nrow(pa_sf)))

# ─────────────────────────────────────────────────────────────────────────────
# 9. SELECT TOP N PER BAND
# ─────────────────────────────────────────────────────────────────────────────

selected <- pa_valid |>
  group_by(elev_band) |>
  arrange(aoh_rank, .by_group = TRUE) |>
  slice_head(n = N_PER_BAND) |>
  ungroup() |>
  mutate(selected = TRUE)

pa_valid <- pa_valid |>
  mutate(selected = ca_id %in% selected$ca_id)

cat(sprintf("\nSelected %d areas total (%d per band × %d bands):\n",
            nrow(selected), N_PER_BAND, length(unique(selected$elev_band))))

# ─────────────────────────────────────────────────────────────────────────────
# 10. DISPLAY RESULTS PER BAND
# ─────────────────────────────────────────────────────────────────────────────

display_band <- function(band_label) {
  cat(sprintf("\n--- %s elevation band ---\n", toupper(band_label)))
  band_local <- band_label
  
  result <- selected |>
    st_drop_geometry() |>
    filter(elev_band == band_local) |>
    arrange(aoh_rank) |>
    select(aoh_rank, nombre_1, pais, mean_elev, elev_range, area_sqkm,
           aoh_mean, aoh_max, weighted_rank)
  
  print(as.data.frame(result))
}

display_band("low")
display_band("mid")
display_band("high")
display_band("multi")

# ─────────────────────────────────────────────────────────────────────────────
# 11. METHOD COMPARISON
# ─────────────────────────────────────────────────────────────────────────────

cat("\n\nAgreement between AOH ranking and weighted index ranking:\n")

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

cat("\nAgreement summary:\n")
print(table(comparison$agreement))

# ─────────────────────────────────────────────────────────────────────────────
# 12. EXPORT
# ─────────────────────────────────────────────────────────────────────────────

cat("\nExporting files...\n")

csv_full <- file.path(OUTPUT_DIR, "nci_prioritization_full.csv")
pa_valid |>
  st_drop_geometry() |>
  select(ca_id, nombre_1, pais, ecosistema, tipo_gover, categoria,
         fecha, area_sqkm, area_ha,
         mean_elev, min_elev, max_elev, elev_range, elev_band,
         aoh_mean, aoh_max, aoh_rank, aoh_max_rank,
         threat_score_occ, endemic_spp_occ,
         weighted_endemism_range, rr_spp_range,
         weighted_index, weighted_rank,
         data_quality, selected) |>
  arrange(elev_band, aoh_rank) |>
  write_csv(csv_full)
cat(sprintf("  ✓ %s\n", csv_full))

csv_selected <- file.path(OUTPUT_DIR, "nci_priority_selected.csv")
selected |>
  st_drop_geometry() |>
  select(ca_id, nombre_1, pais, ecosistema, tipo_gover, categoria,
         fecha, area_sqkm, area_ha,
         mean_elev, elev_range, elev_band,
         aoh_mean, aoh_max, aoh_rank,
         weighted_index, weighted_rank) |>
  arrange(elev_band, aoh_rank) |>
  write_csv(csv_selected)
cat(sprintf("  ✓ %s\n", csv_selected))

gpkg_path <- file.path(OUTPUT_DIR, "nci_priority_areas.gpkg")
st_write(selected, gpkg_path, layer = "priority_areas",
         delete_dsn = TRUE, quiet = TRUE)
cat(sprintf("  ✓ %s\n", gpkg_path))

# Shapefile + zip for GEE upload
ec_gee <- selected |>
  select(ca_id, nombre_1, pais, elev_band, mean_elev, elev_range,
         aoh_mean, aoh_rank) |>
  rename(name = nombre_1, band = elev_band, elev = mean_elev,
         elev_rng = elev_range, aoh = aoh_mean, rank = aoh_rank)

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

cat(sprintf("  Total NCI areas evaluated:    %d\n", nrow(pa_sf)))
cat(sprintf("  Valid for ranking:            %d\n", nrow(pa_valid)))
cat(sprintf("  Selected for threat analysis: %d\n", nrow(selected)))
cat("\nSelected per elevation band:\n")
print(table(selected$elev_band))
cat("\nSelected per country:\n")
print(table(selected$pais))

cat("\nNEXT: Step 02 (buffer zones and sample points) operating on\n")
cat("      these selected priority areas across the full NCI network.\n")

