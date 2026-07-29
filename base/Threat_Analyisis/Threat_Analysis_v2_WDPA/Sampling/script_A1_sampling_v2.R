# ============================================================================
# NCI THREAT ANALYSIS v2 — SCRIPT A1: STRATIFIED SAMPLING
# ============================================================================
# Generates ~14,000 sample points across 6 strata:
#   NCI-Comunidad     ~350 pts   (priority 1 — rarest governance)
#   NCI-ONG           ~550 pts   (priority 2)
#   NCI-Nacional      ~2,000 pts (priority 3)
#   NCI-Subnacional   ~3,000 pts (priority 4)
#   WDPA              ~3,000 pts (non-NCI protected areas)
#   Unprotected       ~5,000 pts (AOI minus NCI minus WDPA)
#
# Overlap handling:
#   NCI takes priority over WDPA (NCI-first rule)
#   Within NCI, overlapping polygons → assigned to rarest governance type
#   Sampling order: Comunidad → ONG → Nacional → Subnacional
#   Each subsequent stratum EXCLUDES previously sampled areas
#
# Output:
#   sample_points_v2.csv        — for GEE upload
#   sample_points_v2.shp        — for spatial verification
#
# Author:   Wilderson Medina PhD / NCI Biodiversity Assessment
# Date:     June 2026
# ============================================================================

library(tidyverse)
library(sf)
library(janitor)
library(stringi)

sf::sf_use_s2(FALSE)
set.seed(42)

# ─────────────────────────────────────────────────────────────────────────────
# 1. CONFIGURATION
# ─────────────────────────────────────────────────────────────────────────────

NCI_SHP    <- "Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp"
WDPA_SHP   <- "Data/Protected_Areas/WDPA/WDPA_MCEPB.shp"
AOI_SHP    <- "Data/Protected_Areas/Programas/Supermosaicos/PA_AOI_threat.shp"

OUTPUT_DIR <- "Output/Threat_Analysis_v2/Sampling"
dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)

EA_CRS <- "+proj=aea +lat_1=-5 +lat_2=2 +lat_0=-1.5 +lon_0=-78 +datum=WGS84"

# Target sample sizes per stratum
TARGETS <- c(
  Comunidad    = 350,
  ONG          = 550,
  Nacional     = 2000,
  Subnacional  = 3000,
  WDPA         = 3000,
  Unprotected  = 5000
)

# Governance type mapping (your data → simplified)
GOV_MAP <- c(
  "Comunidad Local e Ind\u00edgena"        = "Comunidad",
  "Organizaci\u00f3n Sin \u00c1nimo de Lucro" = "ONG",
  "Autoridad Nacional"                      = "Nacional",
  "Autoridad Subnacional"                   = "Subnacional"
)

# ─────────────────────────────────────────────────────────────────────────────
# 2. LOAD SPATIAL LAYERS
# ─────────────────────────────────────────────────────────────────────────────

cat("Loading spatial layers...\n")

normalize_names <- function(x) {
  stri_trans_general(x, "Latin-ASCII") |> trimws()
}

# AOI
aoi <- st_read(AOI_SHP, quiet = TRUE) |>
  st_zm(drop = TRUE) |> st_make_valid() |>
  st_transform(EA_CRS) |>
  st_union() |> st_make_valid() |>
  st_sf(geometry = _)

aoi_area_km2 <- as.numeric(st_area(aoi)) / 1e6
cat(sprintf("  AOI area: %.0f km²\n", aoi_area_km2))

# NCI (full network, individual polygons with attributes)
nci_full <- st_read(NCI_SHP, quiet = TRUE) |>
  clean_names() |>
  st_zm(drop = TRUE) |> st_make_valid() |>
  st_transform(EA_CRS) |>
  mutate(
    ca_id      = seq_len(n()),
    nombre_1   = normalize_names(nombre_1),
    gov_simple = GOV_MAP[tipo_gover],
    area_km2   = as.numeric(st_area(geometry)) / 1e6
  )

# Replace the GOV_MAP approach with this (put it right after nci_full is created):
nci_full <- nci_full |>
  mutate(
    gov_simple = case_when(
      str_detect(tipo_gover, regex("comunidad",    ignore_case = TRUE)) ~ "Comunidad",
      str_detect(tipo_gover, regex("organizaci",   ignore_case = TRUE)) ~ "ONG",
      str_detect(tipo_gover, regex("subnacional",  ignore_case = TRUE)) ~ "Subnacional",
      str_detect(tipo_gover, regex("nacional",     ignore_case = TRUE)) ~ "Nacional",
      TRUE ~ NA_character_
    )
  )

# Clip NCI to AOI
nci_aoi <- suppressWarnings(st_intersection(nci_full, aoi)) |>
  st_make_valid() |>
  filter(!st_is_empty(geometry)) |>
  mutate(area_km2_clip = as.numeric(st_area(geometry)) / 1e6)

cat(sprintf("  NCI areas in AOI: %d\n", nrow(nci_aoi)))

# Governance summary
gov_summary <- nci_aoi |>
  st_drop_geometry() |>
  group_by(gov_simple) |>
  summarise(
    n_areas  = n(),
    area_km2 = round(sum(area_km2_clip, na.rm = TRUE), 1),
    .groups  = "drop"
  ) |>
  arrange(area_km2)

cat("\nGovernance breakdown within AOI:\n")
print(as.data.frame(gov_summary))

# WDPA
wdpa <- st_read(WDPA_SHP, quiet = TRUE) |>
  st_zm(drop = TRUE) |> st_make_valid() |>
  st_transform(EA_CRS)

wdpa_aoi <- suppressWarnings(st_intersection(wdpa, aoi)) |>
  st_make_valid() |>
  filter(!st_is_empty(geometry))

cat(sprintf("  WDPA areas in AOI: %d\n", nrow(wdpa_aoi)))

# ─────────────────────────────────────────────────────────────────────────────
# 3. BUILD NON-OVERLAPPING ZONE POLYGONS
# ─────────────────────────────────────────────────────────────────────────────

cat("\nBuilding non-overlapping zone polygons...\n")
cat("  Priority order: Comunidad → ONG → Nacional → Subnacional → WDPA → Unprotected\n\n")

# NCI dissolved union (for WDPA subtraction)
nci_union <- st_union(nci_aoi) |> st_make_valid()

# WDPA minus NCI overlap
wdpa_zone <- st_difference(st_union(wdpa_aoi) |> st_make_valid(), nci_union) |>
  st_make_valid()
wdpa_zone_area <- as.numeric(st_area(wdpa_zone)) / 1e6
cat(sprintf("  WDPA zone (minus NCI overlap): %.0f km²\n", wdpa_zone_area))

# Unprotected = AOI - NCI - WDPA
all_protected <- st_union(nci_union, st_union(wdpa_aoi) |> st_make_valid()) |>
  st_make_valid()
unprotected_zone <- st_difference(aoi, all_protected) |>
  st_make_valid()
unprot_area <- as.numeric(st_area(unprotected_zone)) / 1e6
cat(sprintf("  Unprotected zone: %.0f km²\n", unprot_area))

# NCI governance zones — non-overlapping, rarest type gets priority
# Strategy: dissolve each governance type, then subtract previously allocated areas

gov_priority <- c("Comunidad", "ONG", "Nacional", "Subnacional")
gov_zones    <- list()
allocated    <- st_sfc(crs = st_crs(nci_aoi))  # empty geometry to accumulate

for (gov in gov_priority) {
  # Get all NCI polygons of this governance type
  gov_polys <- nci_aoi |>
    filter(gov_simple == gov)

  if (nrow(gov_polys) == 0) {
    cat(sprintf("  %s: 0 areas — skipping\n", gov))
    gov_zones[[gov]] <- NULL
    next
  }

  # Dissolve all polygons of this type
  gov_dissolved <- st_union(gov_polys) |> st_make_valid()

  # Subtract previously allocated governance zones (higher priority)
  if (length(allocated) > 0 && !st_is_empty(st_union(allocated))) {
    gov_exclusive <- tryCatch(
      st_difference(gov_dissolved, st_union(allocated) |> st_make_valid()) |>
        st_make_valid(),
      error = function(e) {
        cat(sprintf("  WARNING: overlap subtraction failed for %s, using full polygon\n", gov))
        gov_dissolved
      }
    )
  } else {
    gov_exclusive <- gov_dissolved
  }

  # Filter out empty geometries
  if (st_is_empty(gov_exclusive)) {
    cat(sprintf("  %s: no area remaining after priority subtraction\n", gov))
    gov_zones[[gov]] <- NULL
    next
  }

  gov_area <- as.numeric(st_area(gov_exclusive)) / 1e6
  cat(sprintf("  %s zone (exclusive): %.1f km² (%d source polygons)\n",
              gov, gov_area, nrow(gov_polys)))

  gov_zones[[gov]] <- st_sf(
    gov_simple = gov,
    area_km2   = gov_area,
    geometry   = gov_exclusive
  )

  # Add to allocated
  allocated <- c(allocated, st_geometry(gov_exclusive))
}

# ─────────────────────────────────────────────────────────────────────────────
# 4. SAMPLE POINTS PER STRATUM
# ─────────────────────────────────────────────────────────────────────────────

cat("\n================================================================\n")
cat("  SAMPLING POINTS\n")
cat("================================================================\n\n")

sample_points_all <- list()
pt_counter <- 0L

# Helper: sample n random points within a polygon
sample_zone <- function(polygon, n_target, zone_label, gov_label = NA,
                        extra_attrs = NULL) {
  # Ensure polygon is an sf/sfc object
  if (!inherits(polygon, "sf")) {
    polygon <- st_sf(geometry = polygon, crs = EA_CRS)
  }

  zone_area <- as.numeric(st_area(st_union(polygon))) / 1e6

  # Adjust target if zone is too small
  # Minimum spacing: ~175m between points (1 per ~0.03 km²)
  max_feasible <- floor(zone_area / 0.03)
  n_actual     <- min(n_target, max_feasible)

  if (n_actual < n_target) {
    cat(sprintf("  NOTE: %s target reduced from %d to %d (area = %.1f km²)\n",
                zone_label, n_target, n_actual, zone_area))
  }

  pts <- st_sample(polygon, size = n_actual, type = "random")
  pts_sf <- st_sf(geometry = pts) |>
    mutate(
      pt_id     = seq_len(n()) + pt_counter,
      zone      = zone_label,
      gov_type  = gov_label,
      zone_area_km2 = round(zone_area, 1)
    )

  # Add coordinates in WGS84
  pts_wgs <- st_transform(pts_sf, 4326)
  coords  <- st_coordinates(pts_wgs)
  pts_sf$longitude <- round(coords[, 1], 6)
  pts_sf$latitude  <- round(coords[, 2], 6)

  cat(sprintf("  ✓ %s: %d points sampled (target: %d, area: %.1f km²)\n",
              zone_label, nrow(pts_sf), n_target, zone_area))
  return(pts_sf)
}

# Sample NCI governance strata
for (gov in gov_priority) {
  if (is.null(gov_zones[[gov]])) next

  zone_label <- paste0("NCI_", gov)
  pts <- sample_zone(
    polygon   = gov_zones[[gov]],
    n_target  = TARGETS[[gov]],
    zone_label = zone_label,
    gov_label  = gov
  )
  pt_counter <- pt_counter + nrow(pts)
  sample_points_all[[zone_label]] <- pts
}

# Sample WDPA
wdpa_sf <- st_sf(geometry = wdpa_zone, crs = EA_CRS)
pts_wdpa <- sample_zone(
  polygon    = wdpa_sf,
  n_target   = TARGETS[["WDPA"]],
  zone_label = "WDPA",
  gov_label  = NA_character_
)
pt_counter <- pt_counter + nrow(pts_wdpa)
sample_points_all[["WDPA"]] <- pts_wdpa

# Sample Unprotected
unprot_sf <- st_sf(geometry = unprotected_zone, crs = EA_CRS)
pts_unprot <- sample_zone(
  polygon    = unprot_sf,
  n_target   = TARGETS[["Unprotected"]],
  zone_label = "Unprotected",
  gov_label  = NA_character_
)
pt_counter <- pt_counter + nrow(pts_unprot)
sample_points_all[["Unprotected"]] <- pts_unprot

# ─────────────────────────────────────────────────────────────────────────────
# 5. COMBINE AND ATTRIBUTE NCI POINTS
# ─────────────────────────────────────────────────────────────────────────────

cat("\nCombining all points...\n")

all_pts <- bind_rows(sample_points_all) |>
  mutate(pt_id = seq_len(n()))  # renumber sequentially

cat(sprintf("  Total sample points: %d\n", nrow(all_pts)))

# Summary by stratum
cat("\nSample summary:\n")
all_pts |>
  st_drop_geometry() |>
  count(zone, gov_type, name = "n_points") |>
  as.data.frame() |>
  print(row.names = FALSE)

# Attribute NCI points with area-level info
# Spatial join: find which NCI polygon each NCI point falls in
nci_pts <- all_pts |>
  filter(str_detect(zone, "NCI"))

if (nrow(nci_pts) > 0) {
  # Spatial join to get NCI area attributes
  nci_pts_joined <- st_join(
    nci_pts,
    nci_aoi |> select(ca_id, nombre_1, tipo_gover, categoria,
                      fecha, est_year = fecha, area_km2_clip),
    join = st_intersects,
    left = TRUE,
    largest = TRUE  # if point falls in multiple NCI polygons, take largest
  )

  # Extract establishment year from fecha if est_year is a date
  # (adjust this if your est_year column is already numeric)
  if (is.character(nci_pts_joined$est_year) || inherits(nci_pts_joined$est_year, "Date")) {
    nci_pts_joined <- nci_pts_joined |>
      mutate(est_year = as.integer(format(as.Date(est_year), "%Y")))
  }

  nci_pts_joined <- nci_pts_joined |>
    mutate(age_years = as.integer(format(Sys.Date(), "%Y")) - est_year)

  # Replace NCI points in all_pts
  non_nci_pts <- all_pts |> filter(!str_detect(zone, "NCI"))
  all_pts <- bind_rows(
    nci_pts_joined,
    non_nci_pts |> mutate(
      ca_id = NA_integer_, nombre_1 = NA_character_,
      tipo_gover = NA_character_, categoria = NA_character_,
      fecha = NA, est_year = NA_integer_, area_km2_clip = NA_real_,
      age_years = NA_integer_
    )
  ) |>
    arrange(pt_id)
}

# Create a unified zone column for analysis (NCI vs WDPA vs Unprotected)
all_pts <- all_pts |>
  mutate(
    zone_broad = case_when(
      str_detect(zone, "NCI") ~ "NCI",
      zone == "WDPA"          ~ "WDPA",
      zone == "Unprotected"   ~ "Unprotected",
      TRUE                    ~ zone
    )
  )

# ─────────────────────────────────────────────────────────────────────────────
# 6. EXPORT
# ─────────────────────────────────────────────────────────────────────────────

cat("\nExporting...\n")

# CSV for GEE upload (WGS84 coordinates)
csv_out <- all_pts |>
  st_drop_geometry() |>
  select(pt_id, longitude, latitude, zone, zone_broad, gov_type,
         ca_id, nombre_1, tipo_gover, categoria, est_year, age_years,
         zone_area_km2)

write_csv(csv_out, file.path(OUTPUT_DIR, "sample_points_v2.csv"))
cat(sprintf("  ✓ sample_points_v2.csv (%d rows)\n", nrow(csv_out)))

# Shapefile for GEE asset upload and verification
st_write(
  all_pts |> st_transform(4326),
  file.path(OUTPUT_DIR, "sample_points_v2.shp"),
  delete_dsn = TRUE, quiet = TRUE
)
cat(sprintf("  ✓ sample_points_v2.shp\n"))

# ─────────────────────────────────────────────────────────────────────────────
# 7. SUMMARY
# ─────────────────────────────────────────────────────────────────────────────

cat("\n================================================================\n")
cat("  SAMPLING COMPLETE\n")
cat("================================================================\n\n")

cat("Final sample allocation:\n")
all_pts |>
  st_drop_geometry() |>
  group_by(zone_broad, gov_type) |>
  summarise(n = n(), .groups = "drop") |>
  as.data.frame() |>
  print(row.names = FALSE)

cat(sprintf("\nTotal points: %d\n", nrow(all_pts)))
cat(sprintf("Output: %s\n\n", file.path(OUTPUT_DIR, "sample_points_v2.csv")))

cat("NEXT STEPS:\n")
cat("  1. Upload sample_points_v2.shp to GEE as asset\n")
cat("  2. Run script_A2_gee_extraction_v2.js in GEE Code Editor\n")
cat("  3. Download exported CSV\n")
cat("  4. Proceed to landscape diagnosis (Script B)\n")

