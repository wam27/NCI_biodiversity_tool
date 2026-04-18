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
#      → Source: occurrence data (confirmed species)
#   2. Confirmed endemic species count
#      → Source: occurrence data
#   3. Weighted endemism: Σ(1/range_area_km²)
#      → Source: range data (requires global range sizes)
#   4. Range-restricted species count (range < 50,000 km²)
#      → Source: range data (requires global range sizes)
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
# 1. CONFIGURATION
# ─────────────────────────────────────────────────────────────────────────────

OCC_STATS_XLSX   <- "Z:/NCI_2026/NCI_species_occ2_pa2.xlsx"
RANGE_STATS_XLSX <- "Z:/NCI_2026/NCI_species_ranges2_pa2.xlsx"
PA_SHAPEFILE     <- "Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp"
TARGET_COUNTRY   <- "Ecuador"
OUTPUT_DIR       <- "Data/Threat_Analysis/Ecuador2"
MIN_AREA_HA      <- 100

dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)

# ─────────────────────────────────────────────────────────────────────────────
# 2. HELPER FUNCTIONS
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

cat("Loading species statistics...\n")

spp_occ <- read_excel(OCC_STATS_XLSX) |>
  filter(layer == "pa") |>
  mutate(poly_id = as.integer(poly_id))

spp_range <- read_excel(RANGE_STATS_XLSX) |>
  filter(layer == "pa") |>
  mutate(poly_id = as.integer(poly_id))

cat(sprintf("  Occurrence: %d PAs | Range: %d PAs\n", nrow(spp_occ), nrow(spp_range)))

cat("\nLoading spatial data...\n")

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

cat(sprintf("  Total: %d | Ecuador: %d\n", nrow(pa_sf),
            sum(pa_sf$pais == TARGET_COUNTRY)))

# ─────────────────────────────────────────────────────────────────────────────
# 4. FILTER TO ECUADOR AND JOIN SPECIES DATA
# ─────────────────────────────────────────────────────────────────────────────

cat(sprintf("\nFiltering to %s...\n", TARGET_COUNTRY))

ec_sf <- pa_sf |> filter(pais == TARGET_COUNTRY)

# Occurrence stats (threat_score, endemic_spp from confirmed observations)
ec_occ <- spp_occ |>
  filter(poly_id %in% ec_sf$ca_id) |>
  select(poly_id,
         n_species_occ      = n_species,
         n_threatened_occ   = n_threatened,
         n_endemic_occ      = n_endemic,
         endemic_spp_occ    = endemic_spp,
         threat_score_occ   = threat_score,
         pct_threatened_occ = pct_threatened,
         biodiv_surplus_occ = biodiv_surplus_std)

# Range stats (weighted_endemism, rr_spp require global range sizes)
ec_range <- spp_range |>
  filter(poly_id %in% ec_sf$ca_id) |>
  select(poly_id,
         n_species_range          = n_species,
         n_threatened_range       = n_threatened,
         endemic_spp_range        = endemic_spp,
         rr_spp_range             = rr_spp,
         threat_score_range       = threat_score,
         weighted_endemism_range  = weighted_endemism,
         biodiv_surplus_range     = biodiv_surplus_std)

ec_sf <- ec_sf |>
  left_join(ec_occ, by = c("ca_id" = "poly_id")) |>
  left_join(ec_range, by = c("ca_id" = "poly_id"))

cat(sprintf("  %d with occurrence data | %d with range data\n",
            sum(!is.na(ec_sf$n_species_occ)),
            sum(!is.na(ec_sf$n_species_range))))

# ─────────────────────────────────────────────────────────────────────────────
# 5. FLAG COASTAL AND SMALL AREAS
# ─────────────────────────────────────────────────────────────────────────────

cat("\nFlagging coastal and small areas...\n")

ec_centroids <- suppressWarnings(st_centroid(ec_sf))
ec_coords    <- st_coordinates(ec_centroids)

ec_sf <- ec_sf |>
  mutate(
    centroid_lon   = ec_coords[, 1],
    centroid_lat   = ec_coords[, 2],
    below_min_area = area_ha < MIN_AREA_HA,
    # Coastal heuristic: western coastal plain of Ecuador
    # Threshold set at -79.8 to exclude El Oro foothills
    # (ACMUS EL GUABO, CHILLA, PASAJE are Andean foothills, not coastal)
    coastal_flag = centroid_lon < -79.8 & centroid_lat > -3.5 & centroid_lat < 1.5
  )

cat(sprintf("  Coastal flagged:       %d\n", sum(ec_sf$coastal_flag)))
cat(sprintf("  Below %d ha:           %d\n", MIN_AREA_HA, sum(ec_sf$below_min_area)))
cat(sprintf("  Suitable for analysis: %d\n",
            sum(!ec_sf$coastal_flag & !ec_sf$below_min_area)))

# ─────────────────────────────────────────────────────────────────────────────
# 6. COMPUTE IRREPLACEABILITY INDEX
# ─────────────────────────────────────────────────────────────────────────────
# Components 1-2 from occurrence data (confirmed species)
# Components 3-4 from range data (require range_area_km2 for computation)

cat("\nComputing irreplaceability index...\n")

ec_sf <- ec_sf |>
  mutate(
    # Z-score each component within Ecuador
    # Occurrence-based (confirmed species)
    z_threat_score = z_score(threat_score_occ),
    z_endemic      = z_score(endemic_spp_occ),
    # Range-based (require global range sizes — not available from occurrences)
    z_weighted_end = z_score(weighted_endemism_range),
    z_rr_spp       = z_score(rr_spp_range),

    # Data quality: how many components are available?
    n_components = rowSums(!is.na(cbind(
      z_threat_score, z_endemic, z_weighted_end, z_rr_spp
    ))),
    data_quality = ifelse(n_components >= 3, "complete", "range_only"),

    # Irreplaceability = mean of z-scored components
    irreplaceability = rowMeans(
      cbind(z_threat_score, z_endemic, z_weighted_end, z_rr_spp),
      na.rm = TRUE
    )
  ) |>
  # Rank within data quality group (complete and range-only ranked separately)
  group_by(data_quality) |>
  mutate(irrep_rank = rank(-irreplaceability, ties.method = "min")) |>
  ungroup()

# ─────────────────────────────────────────────────────────────────────────────
# 7. DISPLAY RESULTS
# ─────────────────────────────────────────────────────────────────────────────

cat("\n")
cat("================================================================\n")
cat("  ECUADOR NCI AREAS — IRREPLACEABILITY RANKING\n")
cat("================================================================\n\n")

cat("Top 15 (complete data — 4 components):\n")
cat("──────────────────────────────────────\n")
ec_sf |>
  st_drop_geometry() |>
  filter(data_quality == "complete") |>
  select(irrep_rank, nombre_1, threat_score_occ, endemic_spp_occ,
         rr_spp_range, weighted_endemism_range, irreplaceability) |>
  arrange(irrep_rank) |>
  slice_head(n = 15) |>
  as.data.frame() |>
  print()

cat("\nRange-only areas (2 components — lower confidence):\n")
cat("───────────────────────────────────────────────────\n")
ec_sf |>
  st_drop_geometry() |>
  filter(data_quality == "range_only") |>
  select(irrep_rank, nombre_1, rr_spp_range, weighted_endemism_range,
         irreplaceability) |>
  arrange(irrep_rank) |>
  as.data.frame() |>
  print()

cat(sprintf("\nTotal areas:           %d\n", nrow(ec_sf)))
cat(sprintf("Complete data:         %d\n", sum(ec_sf$data_quality == "complete")))
cat(sprintf("Range-only:            %d\n", sum(ec_sf$data_quality == "range_only")))
cat(sprintf("Coastal (excluded):    %d\n", sum(ec_sf$coastal_flag)))
cat(sprintf("Too small (excluded):  %d\n", sum(ec_sf$below_min_area)))
cat(sprintf("Suitable for analysis: %d\n",
            sum(!ec_sf$coastal_flag & !ec_sf$below_min_area)))

# ─────────────────────────────────────────────────────────────────────────────
# 8. STRATIFICATION SUMMARY
# ─────────────────────────────────────────────────────────────────────────────

cat("\n\nStratification variables:\n")
cat("────────────────────────\n")

cat("\nGovernance type:\n")
ec_sf |> st_drop_geometry() |> count(tipo_gover) |> as.data.frame() |> print()

cat("\nEcosystem type:\n")
ec_sf |> st_drop_geometry() |> count(ecosistema) |> as.data.frame() |> print()

cat("\nEstablishment year:\n")
ec_sf |>
  st_drop_geometry() |>
  mutate(est_year = as.integer(format(as.Date(fecha), "%Y"))) |>
  count(est_year) |>
  as.data.frame() |>
  print()

# ─────────────────────────────────────────────────────────────────────────────
# 9. EXPORT
# ─────────────────────────────────────────────────────────────────────────────

cat("\nExporting files...\n")

# CSV — full table
csv_path <- file.path(OUTPUT_DIR, "ec_irreplaceability.csv")
ec_sf |>
  st_drop_geometry() |>
  select(ca_id, nombre_1, pais, tipo_gover, categoria, ecosistema,
         fecha, area_sqkm, area_ha,
         n_species_occ, threat_score_occ, endemic_spp_occ,
         weighted_endemism_range, rr_spp_range,
         z_threat_score, z_endemic, z_weighted_end, z_rr_spp,
         irreplaceability, irrep_rank, data_quality,
         coastal_flag, below_min_area,
         centroid_lon, centroid_lat) |>
  arrange(data_quality, irrep_rank) |>
  write_csv(csv_path)
cat(sprintf("  ✓ %s\n", csv_path))

# GeoPackage — spatial file for Step 02
gpkg_path <- file.path(OUTPUT_DIR, "ec_nci_areas.gpkg")
st_write(ec_sf, gpkg_path, layer = "nci_ecuador",
         delete_dsn = TRUE, quiet = TRUE)
cat(sprintf("  ✓ %s\n", gpkg_path))

# Shapefile + zip for GEE upload (suitable areas only)
ec_gee <- ec_sf |>
  filter(!coastal_flag, !below_min_area) |>
  select(ca_id, nombre_1, pais, tipo_gover, fecha, area_sqkm,
         irreplaceability, irrep_rank) |>
  rename(name = nombre_1, gov = tipo_gover, area = area_sqkm,
         irrep = irreplaceability, rank = irrep_rank)

shp_dir <- file.path(OUTPUT_DIR, "nci_inside")
dir.create(shp_dir, recursive = TRUE, showWarnings = FALSE)
st_write(ec_gee, file.path(shp_dir, "nci_inside.shp"),
         delete_dsn = TRUE, quiet = TRUE)

shp_files <- list.files(shp_dir, pattern = "^nci_inside\\.", full.names = FALSE)
zip_path  <- file.path(OUTPUT_DIR, "nci_inside.zip")
if (file.exists(zip_path)) file.remove(zip_path)

old_wd <- setwd(shp_dir)
on.exit(setwd(old_wd), add = TRUE)
zip(zipfile = normalizePath(file.path("..", "nci_inside.zip"), mustWork = FALSE),
    files = shp_files)
setwd(old_wd)
on.exit(NULL)
unlink(shp_dir, recursive = TRUE)

if (file.exists(zip_path)) {
  cat(sprintf("  ✓ %s (%.1f KB)\n", zip_path, file.info(zip_path)$size / 1024))
} else {
  cat(sprintf("  ✗ %s — zip failed\n", zip_path))
}

# ─────────────────────────────────────────────────────────────────────────────
# 10. SUMMARY
# ─────────────────────────────────────────────────────────────────────────────

cat("\n================================================================\n")
cat("  STEP 01 COMPLETE\n")
cat("================================================================\n\n")
cat(sprintf("  Ecuador NCI areas:       %d\n", nrow(ec_sf)))
cat(sprintf("  Suitable for analysis:   %d\n",
            sum(!ec_sf$coastal_flag & !ec_sf$below_min_area)))
cat(sprintf("  Complete data:           %d\n", sum(ec_sf$data_quality == "complete")))
cat(sprintf("  Range-only (flagged):    %d\n", sum(ec_sf$data_quality == "range_only")))
cat("\nNEXT: Run Step 02 to generate buffer zones and sample points.\n")
