# ============================================================================
# NCI THREAT ANALYSIS — SCRIPT 2: STRATIFIED RANDOM SAMPLING
# ============================================================================
# Generates 5,000 random sample points inside NCI areas and 5,000 inside
# the truly unprotected zone (AOI minus NCI minus WDPA).
#
# NCI points are attributed with host PA characteristics (governance type,
# category, establishment date, area) for use in future analyses.
# Unprotected points carry no PA attributes — they are the control zone.
#
# Outputs:
#   CSV:     sample_points.csv        — full attribute table
#   GPKG:    sample_points.gpkg       — spatial file with attributes
#   ZIP:     sample_points.zip        — zipped shapefile for GEE upload
#
# NEXT STEP: Upload sample_points.zip to GEE as an asset, then run Script 3
# (GEE JavaScript) to extract Hansen, FIRMS, and covariates at each point.
#
# Author:   Wilderson Medina PhD / NCI Biodiversity Assessment
# Date:     May 2026
# ============================================================================

library(tidyverse)
library(sf)

sf::sf_use_s2(FALSE)

# ─────────────────────────────────────────────────────────────────────────────
# 1. CONFIGURATION
# ─────────────────────────────────────────────────────────────────────────────

AOI_SHP  <- "Data/Protected_Areas/Programas/Supermosaicos/PA_AOI_threat.shp"
NCI_SHP  <- "Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp"
WDPA_SHP <- "Data/Protected_Areas/WDPA/WDPA_MCEPB.shp"

OUTPUT_DIR <- "Output/Threat_Analysis/Sampling"
dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)

# Points per zone
POINTS_NCI         <- 5000
POINTS_UNPROTECTED <- 5000

# Equal-area projection for Ecuador
EA_CRS <- "+proj=aea +lat_1=-5 +lat_2=2 +lat_0=-1.5 +lon_0=-78 +datum=WGS84"

set.seed(42)

# ─────────────────────────────────────────────────────────────────────────────
# 2. LOAD AND PREPARE SPATIAL DATA
# ─────────────────────────────────────────────────────────────────────────────

cat("Loading shapefiles...\n")

normalize_names <- function(x) {
  stringi::stri_trans_general(x, "Latin-ASCII") |> trimws()
}

# AOI
aoi <- st_read(AOI_SHP, quiet = TRUE) |>
  st_zm(drop = TRUE) |>
  st_make_valid() |>
  st_transform(EA_CRS) |>
  st_union() |>
  st_make_valid() |>
  st_sf(geometry = _)

# NCI — assign stable ca_id and normalize names
nci_full <- st_read(NCI_SHP, quiet = TRUE) |>
  janitor::clean_names() |>
  st_zm(drop = TRUE) |>
  st_make_valid() |>
  st_transform(EA_CRS) |>
  mutate(
    ca_id      = seq_len(n()),
    nombre_1   = normalize_names(nombre_1),
    pais       = normalize_names(pais),
    tipo_gover = normalize_names(tipo_gover),
    categoria  = normalize_names(categoria),
    area_ha    = hectareas,
    area_km2   = hectareas / 100
  )

# WDPA — mask only
wdpa_full <- st_read(WDPA_SHP, quiet = TRUE) |>
  janitor::clean_names() |>
  st_zm(drop = TRUE) |>
  st_make_valid() |>
  st_transform(EA_CRS)

cat(sprintf("  NCI areas (network): %d\n", nrow(nci_full)))

# ─────────────────────────────────────────────────────────────────────────────
# 3. CLIP TO AOI AND BUILD ZONES
# ─────────────────────────────────────────────────────────────────────────────

cat("\nBuilding zones...\n")

nci_aoi <- suppressWarnings(st_intersection(nci_full, aoi)) |>
  st_make_valid() |>
  filter(!st_is_empty(geometry))

wdpa_aoi <- suppressWarnings(st_intersection(wdpa_full, aoi)) |>
  st_make_valid() |>
  filter(!st_is_empty(geometry))

# Dissolved unions for zone geometry
nci_union  <- st_union(nci_aoi)  |> st_make_valid()
wdpa_union <- st_union(wdpa_aoi) |> st_make_valid()

# NCI zone = all NCI area within AOI
zone_nci <- nci_union

# Unprotected = AOI minus NCI minus WDPA
protection_mask   <- st_union(nci_union, wdpa_union) |> st_make_valid()
zone_unprotected  <- st_difference(st_geometry(aoi), protection_mask) |>
  st_make_valid()

# Report zone areas
nci_area_km2         <- as.numeric(st_area(zone_nci))        / 1e6
unprotected_area_km2 <- as.numeric(st_area(zone_unprotected)) / 1e6

cat(sprintf("  NCI zone:     %.1f km²\n", nci_area_km2))
cat(sprintf("  Unprotected:  %.1f km²\n", unprotected_area_km2))
cat(sprintf("  NCI areas inside AOI: %d\n", nrow(nci_aoi)))

# ─────────────────────────────────────────────────────────────────────────────
# 4. GENERATE RANDOM SAMPLE POINTS
# ─────────────────────────────────────────────────────────────────────────────

cat(sprintf("\nSampling %d NCI points and %d Unprotected points...\n",
            POINTS_NCI, POINTS_UNPROTECTED))

# NCI points
cat("  Sampling NCI zone...\n")
pts_nci <- suppressMessages(
  st_sample(zone_nci, size = POINTS_NCI, type = "random")
) |>
  st_sf(zone = "NCI", geometry = _)

cat(sprintf("    Generated: %d points\n", nrow(pts_nci)))

# Unprotected points
cat("  Sampling Unprotected zone...\n")
pts_unprotected <- suppressMessages(
  st_sample(zone_unprotected, size = POINTS_UNPROTECTED, type = "random")
) |>
  st_sf(zone = "Unprotected", geometry = _)

cat(sprintf("    Generated: %d points\n", nrow(pts_unprotected)))

# Combine and assign unique point ID
all_points <- rbind(pts_nci, pts_unprotected)
all_points$pt_id <- seq_len(nrow(all_points))

cat(sprintf("\n  Total points: %d\n", nrow(all_points)))
print(table(all_points$zone))

# ─────────────────────────────────────────────────────────────────────────────
# 5. ATTRIBUTE NCI POINTS WITH HOST PA CHARACTERISTICS
# ─────────────────────────────────────────────────────────────────────────────

cat("\nAttributing NCI points with host PA characteristics...\n")

# Attributes to carry from NCI polygons
nci_attrs <- nci_aoi |>
  select(ca_id, nombre_1, tipo_gover, categoria, fecha, area_ha, area_km2)

# Spatial join — NCI points only
pts_nci_attr <- all_points |>
  filter(zone == "NCI") |>
  st_join(nci_attrs, join = st_intersects, left = TRUE) |>
  group_by(pt_id) |>
  slice(1) |>        # keep first match if point touches boundary of two areas
  ungroup()

# Unprotected points — no PA attributes
pts_unprot_attr <- all_points |>
  filter(zone == "Unprotected") |>
  mutate(
    ca_id      = NA_integer_,
    nombre_1   = NA_character_,
    tipo_gover = NA_character_,
    categoria  = NA_character_,
    fecha      = NA,
    area_ha    = NA_real_,
    area_km2   = NA_real_
  )

# Recombine
all_points_attr <- bind_rows(pts_nci_attr, pts_unprot_attr) |>
  arrange(pt_id) |>
  mutate(
    est_year  = ifelse(!is.na(fecha),
                       as.integer(format(as.Date(fecha), "%Y")),
                       NA_integer_),
    age_years = ifelse(!is.na(est_year), 2026L - est_year, NA_integer_)
  )

# Attribution check
n_nci_attributed <- sum(!is.na(all_points_attr$ca_id))
cat(sprintf("  NCI points with PA attribution: %d / %d\n",
            n_nci_attributed, POINTS_NCI))

# ─────────────────────────────────────────────────────────────────────────────
# 6. DIAGNOSTICS
# ─────────────────────────────────────────────────────────────────────────────

cat("\n--- SAMPLE POINT DIAGNOSTICS ---\n\n")

cat("Points per zone:\n")
print(table(all_points_attr$zone))

cat("\nNCI points — governance distribution:\n")
all_points_attr |>
  st_drop_geometry() |>
  filter(zone == "NCI", !is.na(tipo_gover)) |>
  count(tipo_gover, name = "n_points") |>
  mutate(pct = round(n_points / sum(n_points) * 100, 1)) |>
  arrange(desc(n_points)) |>
  as.data.frame() |>
  print(row.names = FALSE)

cat("\nNCI points — establishment year distribution:\n")
all_points_attr |>
  st_drop_geometry() |>
  filter(zone == "NCI", !is.na(est_year)) |>
  count(est_year, name = "n_points") |>
  arrange(est_year) |>
  as.data.frame() |>
  print()

cat("\nNCI points — top 5 areas by point count:\n")
all_points_attr |>
  st_drop_geometry() |>
  filter(zone == "NCI", !is.na(nombre_1)) |>
  count(nombre_1, name = "n_points") |>
  arrange(desc(n_points)) |>
  slice_head(n = 5) |>
  as.data.frame() |>
  print(row.names = FALSE)

# ─────────────────────────────────────────────────────────────────────────────
# 7. EXPORT
# ─────────────────────────────────────────────────────────────────────────────

cat("\nExporting files...\n")

# Transform to WGS84 for GEE
all_points_wgs <- st_transform(all_points_attr, 4326)

# Add coordinates for reference
coords <- st_coordinates(all_points_wgs)
all_points_wgs$longitude <- coords[, 1]
all_points_wgs$latitude  <- coords[, 2]

# 7a. CSV
csv_path <- file.path(OUTPUT_DIR, "sample_points.csv")
all_points_wgs |>
  st_drop_geometry() |>
  select(pt_id, zone, longitude, latitude,
         ca_id, nombre_1, tipo_gover, categoria,
         fecha, est_year, age_years, area_ha, area_km2) |>
  write_csv(csv_path)
cat(sprintf("  ✓ %s\n", csv_path))

# 7b. GeoPackage
gpkg_path <- file.path(OUTPUT_DIR, "sample_points.gpkg")
st_write(all_points_wgs, gpkg_path,
         layer = "sample_points", delete_dsn = TRUE, quiet = TRUE)
cat(sprintf("  ✓ %s\n", gpkg_path))

# 7c. Shapefile + zip for GEE upload
#     Column names shortened to 10-char shapefile limit
pts_export <- all_points_wgs |>
  rename(
    nci_name  = nombre_1,
    gov       = tipo_gover,
    category  = categoria,
    est_date  = fecha,
    nci_ha    = area_ha,
    nci_km2   = area_km2
  ) |>
  select(pt_id, zone, longitude, latitude,
         ca_id, nci_name, gov, category,
         est_date, est_year, age_years, nci_ha, nci_km2)

shp_dir <- file.path(OUTPUT_DIR, "sample_points_shp")
dir.create(shp_dir, showWarnings = FALSE)

st_write(pts_export,
         file.path(shp_dir, "sample_points.shp"),
         delete_dsn = TRUE, quiet = TRUE)

shp_files <- list.files(shp_dir, pattern = "^sample_points\\.",
                        full.names = FALSE)
zip_path <- file.path(OUTPUT_DIR, "sample_points.zip")
if (file.exists(zip_path)) file.remove(zip_path)

old_wd <- setwd(shp_dir)
on.exit(setwd(old_wd), add = TRUE)
zip(zipfile = normalizePath(file.path("..", "sample_points.zip"),
                            mustWork = FALSE),
    files   = shp_files)
setwd(old_wd)
on.exit(NULL)
unlink(shp_dir, recursive = TRUE)

if (file.exists(zip_path)) {
  cat(sprintf("  ✓ %s (%.1f KB)\n", zip_path,
              file.info(zip_path)$size / 1024))
}

# ─────────────────────────────────────────────────────────────────────────────
# 8. SUMMARY
# ─────────────────────────────────────────────────────────────────────────────

cat("\n================================================================\n")
cat("  SCRIPT 2 COMPLETE — POINTS READY FOR GEE\n")
cat("================================================================\n\n")

cat(sprintf("  Total sample points:         %d\n", nrow(all_points_wgs)))
cat(sprintf("    NCI zone:                  %d\n",
            sum(all_points_wgs$zone == "NCI")))
cat(sprintf("    Unprotected zone:          %d\n",
            sum(all_points_wgs$zone == "Unprotected")))
cat(sprintf("  NCI points attributed:       %d\n", n_nci_attributed))

cat("\nFiles created:\n")
cat(sprintf("  %-45s — attribute table\n",   csv_path))
cat(sprintf("  %-45s — spatial file\n",      gpkg_path))
cat(sprintf("  %-45s — GEE upload\n",        zip_path))

cat("\nNEXT STEPS:\n")
cat("  1. Upload sample_points.zip to GEE as an asset\n")
cat("  2. Run Script 3 (GEE) to extract covariates and outcomes\n")
cat("  3. Return CSV from GEE and proceed to Script 4 (diagnosis)\n")
