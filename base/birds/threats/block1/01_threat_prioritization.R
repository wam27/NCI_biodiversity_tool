# ============================================================================
# NCI THREAT ANALYSIS — STEP 1: PRIORITIZE CONSERVATION UNITS
# ============================================================================
# Purpose:  Rank NCI conservation areas for threat monitoring based on
#           biodiversity metrics from Report No. 02 (v2.4).
#           Prioritizes OCCURRENCE data; uses range data only for metrics
#           unavailable from occurrences (range rarity, range-restricted counts).
#
# Inputs:   NCI_species_pa_occ.xlsx   (confirmed species per PA)
#           NCI_species_pa_ranges.xlsx (potential species per PA — for range rarity)
#           PA shapefile              (for area calculation)
#
# Output:   priority_areas.csv — ranked list with biodiversity scores
#           priority_areas.gpkg — spatial file of selected areas + buffers
#
# Author:   Wilderson Medina PhD / NCI Biodiversity Assessment
# Date:     April 2026
# ============================================================================

setwd("//NASWIL/home/NCI_2026")

library(tidyverse)
library(sf)
library(readxl)
library(janitor)

# ─────────────────────────────────────────────────────────────────────────────
# 1. CONFIGURATION — adjust paths to your local setup
# ─────────────────────────────────────────────────────────────────────────────

# Paths — CHANGE THESE to match your directory structure
PA_SHAPEFILE   <- "Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp"
PA_OCC_XLSX    <- "NCI_species_pa_occ.xlsx"      # occurrence data (primary)
PA_RANGE_XLSX  <- "NCI_species_pa_ranges.xlsx"    # range data (supplementary)
OUTPUT_DIR     <- "Data/Threat_Analysis"

# Create output directory if it doesn't exist
dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)

# Minimum area threshold in hectares — below this, pixel counts are too noisy
MIN_AREA_HA <- 100

# How many top areas per tier?
N_TIER1 <- 15
N_TIER2 <- 15

# ─────────────────────────────────────────────────────────────────────────────
# 2. LOAD OCCURRENCE DATA (PRIMARY SOURCE)
# ─────────────────────────────────────────────────────────────────────────────

cat("Loading occurrence data...\n")
pa_occ <- read_excel(PA_OCC_XLSX) |>
  filter(layer == "pa") |>
  mutate(poly_id = trimws(poly_id))



cat(sprintf("  → %d conservation areas with occurrence data\n", nrow(pa_occ)))

# ─────────────────────────────────────────────────────────────────────────────
# 3. LOAD RANGE DATA (SUPPLEMENTARY — for range rarity only)
# ─────────────────────────────────────────────────────────────────────────────

cat("Loading range data (for supplementary metrics)...\n")
pa_range <- read_excel(PA_RANGE_XLSX) |>
  filter(layer == "pa") |>
  mutate(poly_id = trimws(poly_id))

cat(sprintf("  → %d conservation areas with range data\n", nrow(pa_range)))

# ─────────────────────────────────────────────────────────────────────────────
# 4. LOAD SPATIAL DATA (for area computation)
# ─────────────────────────────────────────────────────────────────────────────

cat("Loading spatial data...\n")
pa_sf <- st_read(PA_SHAPEFILE, quiet = TRUE) |>
  clean_names() |>
  st_zm(drop = TRUE) |>
  st_make_valid()

pa_sf2$ca_id          <- seq_len(nrow(pa_sf))

# Normalize name column — adjust 'nombre_1' if your column is named differently
NAME_COL <- "nombre_1"  # <-- CHANGE if your shapefile uses a different column
COUNTRY_COL <- "pais"   # <-- CHANGE if needed

pa_sf <- pa_sf |>
  mutate(
    poly_id  = stringi::stri_trans_general(trimws(.data[[NAME_COL]]), "Latin-ASCII"),
    pais     = stringi::stri_trans_general(trimws(.data[[COUNTRY_COL]]), "Latin-ASCII")
  )

# # Compute area in hectares using an equal-area projection
# pa_sf_proj <- pa_sf |> st_transform(9377)
# pa_sf$area_ha  <- as.numeric(st_area(pa_sf_proj)) / 10000
# pa_sf$area_km2 <- pa_sf$area_ha / 100
# 
# cat(sprintf("  → %d polygons loaded, total area: %.0f km²\n",
#             nrow(pa_sf), sum(pa_sf$area_km2, na.rm = TRUE)))

# ─────────────────────────────────────────────────────────────────────────────
# 5. COMPUTE THREAT SCORE FROM OCCURRENCE DATA
# ─────────────────────────────────────────────────────────────────────────────
# The Excel files contain n_threatened but not the weighted threat score.
# We compute a simple version here. If you have the full species-level data
# with IUCN categories, replace this with the weighted version (CR=4, EN=3, VU=2).

# For now, use n_threatened as a proxy. If your occurrence data includes
# the threatened_list column, we can parse it to estimate the score.

compute_approx_threat_score <- function(n_thr) {
  # Approximate: assume average threat weight ~2.5 (mix of VU, EN, CR)
  # This is a placeholder — replace with actual weighted score when available
  round(n_thr * 2.5)
}

# ─────────────────────────────────────────────────────────────────────────────
# 6. BUILD PRIORITIZATION TABLE
# ─────────────────────────────────────────────────────────────────────────────

cat("Building prioritization table...\n")

# Get area info from spatial data
area_info <- pa_sf |>
  st_drop_geometry() |>
  select(poly_id, pais, area_ha, area_sqkm) |>
  distinct(poly_id, .keep_all = TRUE)

# Build the main table from OCCURRENCE data (primary)
priority <- pa_occ |>
  select(poly_id, pais_occ = pais,
         n_species_occ = n_species,
         n_threatened_occ = n_threatened,
         n_endemic_occ = n_endemic) |>
  # Join area information
  left_join(area_info, by = "poly_id", suffix = c("_occ", "")) |>
  mutate(pais = coalesce(pais, pais_occ)) |>
  select(-pais_occ) |>
  # Join RANGE data — only for metrics not available from occurrences
  left_join(
    pa_range |>
      select(poly_id,
             n_species_range = n_species,
             n_threatened_range = n_threatened,
             n_endemic_range = n_endemic),
    by = "poly_id"
  ) |>
  mutate(
    # Compute derived metrics
    approx_threat_score = compute_approx_threat_score(n_threatened_occ),
    pct_threatened_occ  = round(n_threatened_occ / pmax(n_species_occ, 1) * 100, 1),
    log_density_occ     = round(log(1 + n_species_occ / pmax(area_sqkm, 0.01)), 2),

    # Filter: exclude very small areas where pixel analysis would be unreliable
    meets_size_threshold = area_ha >= MIN_AREA_HA
  ) |>
  filter(!is.na(area_ha))

cat(sprintf("  → %d areas with complete data\n", nrow(priority)))
cat(sprintf("  → %d areas meet minimum size threshold (>= %d ha)\n",
            sum(priority$meets_size_threshold, na.rm = TRUE), MIN_AREA_HA))

# ─────────────────────────────────────────────────────────────────────────────
# 7. COMPOSITE PRIORITY SCORE
# ─────────────────────────────────────────────────────────────────────────────
# We create a composite score that balances:
#   - Confirmed threatened species count (occurrence data)
#   - Confirmed endemic species count (occurrence data)
#   - Percentage of threatened species (occurrence data)
#   - Area vulnerability: smaller areas are more vulnerable to proportional loss
#
# Each component is scaled to [0, 1] and then combined.

scale_01 <- function(x) {
  rng <- range(x, na.rm = TRUE)
  if (rng[1] == rng[2]) return(rep(0.5, length(x)))
  (x - rng[1]) / (rng[2] - rng[1])
}

priority <- priority |>
  filter(meets_size_threshold) |>
  mutate(
    # Scale each component to 0-1
    s_threatened = scale_01(n_threatened_occ),
    s_endemic    = scale_01(n_endemic_occ),
    s_pct_thr    = scale_01(pct_threatened_occ),
    # Inverse of area: smaller areas get higher vulnerability score
    s_vulnerability = scale_01(1 / pmax(area_sqkm, 0.1)),

    # Composite score — weights reflect conservation priority logic
    # Threatened species matter most (0.35)
    # Endemics are irreplaceable (0.25)
    # Proportion threatened reflects concentration of risk (0.20)
    # Small area vulnerability (0.20)
    composite_score = round(
      0.35 * s_threatened +
      0.25 * s_endemic +
      0.20 * s_pct_thr +
      0.20 * s_vulnerability,
      3
    )
  ) |>
  arrange(desc(composite_score))

# ─────────────────────────────────────────────────────────────────────────────
# 8. ASSIGN TIERS
# ─────────────────────────────────────────────────────────────────────────────

priority <- priority |>
  mutate(
    tier = case_when(
      row_number() <= N_TIER1              ~ "Tier 1 — Highest Priority",
      row_number() <= N_TIER1 + N_TIER2    ~ "Tier 2 — High Priority",
      TRUE                                 ~ "Tier 3 — Monitor"
    )
  )

# ─────────────────────────────────────────────────────────────────────────────
# 9. DISPLAY RESULTS
# ─────────────────────────────────────────────────────────────────────────────

cat("\n")
cat("═══════════════════════════════════════════════════════════════════\n")
cat("  NCI CONSERVATION AREAS — THREAT MONITORING PRIORITY RANKING\n")
cat("  Based on confirmed (occurrence) biodiversity data\n")
cat("═══════════════════════════════════════════════════════════════════\n\n")

tier1 <- priority |> filter(str_detect(tier, "Tier 1"))
cat(sprintf("TIER 1 — HIGHEST PRIORITY (%d areas):\n", nrow(tier1)))
cat("─────────────────────────────────────────────────────────────────\n")
tier1 |>
  select(poly_id, pais, n_species_occ, n_threatened_occ, n_endemic_occ,
         pct_threatened_occ, area_sqkm, composite_score) |>
  print(n = N_TIER1)

cat("\n")
tier2 <- priority |> filter(str_detect(tier, "Tier 2"))
cat(sprintf("TIER 2 — HIGH PRIORITY (%d areas):\n", nrow(tier2)))
cat("─────────────────────────────────────────────────────────────────\n")
tier2 |>
  select(poly_id, pais, n_species_occ, n_threatened_occ, n_endemic_occ,
         pct_threatened_occ, area_sqkm, composite_score) |>
  print(n = N_TIER2)

# ─────────────────────────────────────────────────────────────────────────────
# 10. EXPORT
# ─────────────────────────────────────────────────────────────────────────────

# CSV for reference
output_csv <- file.path(OUTPUT_DIR, "priority_areas.csv")
priority |>
  select(tier, poly_id, pais, area_ha, area_sqkm,
         n_species_occ, n_threatened_occ, n_endemic_occ,
         pct_threatened_occ, approx_threat_score,
         n_species_range, n_threatened_range, n_endemic_range,
         log_density_occ, composite_score) |>
  write_csv(output_csv)

cat(sprintf("\n✓ Priority table saved to: %s\n", output_csv))

# Spatial file — Tier 1 and 2 polygons for GEE upload
tier12_ids <- priority |>
  filter(str_detect(tier, "Tier 1|Tier 2")) |>
  pull(poly_id)

tier12_sf <- pa_sf |>
  filter(poly_id %in% tier12_ids) |>
  left_join(
    priority |> select(poly_id, tier, composite_score,
                       n_threatened_occ, n_endemic_occ, pct_threatened_occ),
    by = "poly_id"
  )

output_gpkg <- file.path(OUTPUT_DIR, "priority_areas.gpkg")
st_write(tier12_sf, output_gpkg, layer = "priority_areas",
         delete_dsn = TRUE, quiet = TRUE)

cat(sprintf("✓ Spatial file saved to: %s\n", output_gpkg))
cat(sprintf("  → %d Tier 1+2 areas ready for spatial preparation\n\n", nrow(tier12_sf)))

# Also export as GeoJSON for GEE upload
output_geojson <- file.path(OUTPUT_DIR, "priority_areas.geojson")
st_write(tier12_sf |> select(poly_id, pais, tier, composite_score),
         output_geojson, delete_dsn = TRUE, quiet = TRUE)
cat(sprintf("✓ GeoJSON for GEE upload saved to: %s\n", output_geojson))
