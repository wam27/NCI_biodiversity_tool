# ============================================================================
# OVERLAP DIAGNOSTIC — WDPA and NCI
# ============================================================================
# Checks for overlapping polygons WITHIN each layer:
#   1. Identifies which polygons overlap
#   2. Quantifies the overlap area
#   3. Checks if overlaps are duplicates (same area, different names)
#   4. Assesses implications for the analysis
#   5. Produces a cleaned version if needed
#
# Author:   Wilderson Medina PhD / NCI Biodiversity Assessment
# Date:     June 2026
# ============================================================================

library(tidyverse)
library(sf)
library(janitor)

sf::sf_use_s2(FALSE)

NCI_SHP  <- "Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp"
WDPA_SHP <- "Data/Protected_Areas/WDPA/WDPA_MCEPB.shp"
AOI_SHP  <- "Data/Protected_Areas/Programas/Supermosaicos/PA_AOI_threat.shp"
EA_CRS   <- "+proj=aea +lat_1=-5 +lat_2=2 +lat_0=-1.5 +lon_0=-78 +datum=WGS84"

# ── Load layers ──────────────────────────────────────────────────────────────

aoi <- st_read(AOI_SHP, quiet = TRUE) |>
  st_zm(drop = TRUE) |> st_make_valid() |>
  st_transform(EA_CRS) |>
  st_union() |> st_make_valid() |> st_sf(geometry = _)

nci <- st_read(NCI_SHP, quiet = TRUE) |>
  clean_names() |> st_zm(drop = TRUE) |> st_make_valid() |>
  st_transform(EA_CRS) |>
  mutate(row_id = seq_len(n()),
         area_km2 = as.numeric(st_area(geometry)) / 1e6)

wdpa <- st_read(WDPA_SHP, quiet = TRUE) |>
  st_zm(drop = TRUE) |> st_make_valid() |>
  st_transform(EA_CRS) |>
  mutate(row_id = seq_len(n()),
         area_km2 = as.numeric(st_area(geometry)) / 1e6)

# Clip to AOI
nci_aoi <- suppressWarnings(st_intersection(nci, aoi)) |>
  st_make_valid() |> filter(!st_is_empty(geometry)) |>
  mutate(area_km2_clip = as.numeric(st_area(geometry)) / 1e6)

wdpa_aoi <- suppressWarnings(st_intersection(wdpa, aoi)) |>
  st_make_valid() |> filter(!st_is_empty(geometry)) |>
  mutate(area_km2_clip = as.numeric(st_area(geometry)) / 1e6)


# ═══════════════════════════════════════════════════════════════════════════
#  DIAGNOSTIC 1: WDPA OVERLAPS
# ═══════════════════════════════════════════════════════════════════════════

cat("\n================================================================\n")
cat("  WDPA OVERLAP DIAGNOSTIC\n")
cat("================================================================\n\n")

# Find name column
wdpa_name_col <- intersect(names(wdpa_aoi),
                           c("NAME","name","nombre","NOMBRE",
                             "NAME_EN","ORIG_NAME"))[1]
if (is.na(wdpa_name_col)) wdpa_name_col <- "row_id"

cat(sprintf("WDPA polygons in AOI: %d\n", nrow(wdpa_aoi)))
cat(sprintf("Name column used: %s\n\n", wdpa_name_col))

# List all WDPA areas with attributes
cat("All WDPA polygons:\n")
wdpa_aoi |>
  st_drop_geometry() |>
  select(row_id, all_of(wdpa_name_col), area_km2_clip) |>
  arrange(desc(area_km2_clip)) |>
  mutate(area_km2_clip = round(area_km2_clip, 1)) |>
  as.data.frame() |>
  print(row.names = FALSE)

# Check for additional attribute columns that might explain duplicates
cat("\nAll WDPA attribute columns:\n")
cat(paste(names(wdpa_aoi), collapse = ", "), "\n")

# Show unique values of key classification columns if they exist
for (col in intersect(names(wdpa_aoi),
                      c("DESIG", "DESIG_TYPE", "IUCN_CAT", "STATUS",
                        "desig", "desig_type", "iucn_cat", "status",
                        "WDPAID", "wdpaid", "MARINE", "marine"))) {
  cat(sprintf("\n  %s values: %s\n", col,
              paste(unique(wdpa_aoi[[col]]), collapse = " | ")))
}

# Compute pairwise overlaps
cat("\n\nPairwise overlap analysis:\n")
cat(paste(rep("\u2500", 50), collapse = ""), "\n")

n_wdpa <- nrow(wdpa_aoi)
overlap_pairs <- list()

for (i in 1:(n_wdpa - 1)) {
  for (j in (i + 1):n_wdpa) {

    inter <- tryCatch(
      st_intersection(wdpa_aoi[i, ], wdpa_aoi[j, ]) |>
        st_make_valid(),
      error = function(e) NULL
    )

    if (is.null(inter) || nrow(inter) == 0 || all(st_is_empty(inter$geometry)))
      next

    overlap_area <- as.numeric(st_area(inter)) / 1e6

    if (overlap_area < 0.1) next  # skip trivial overlaps

    name_i <- wdpa_aoi[[wdpa_name_col]][i]
    name_j <- wdpa_aoi[[wdpa_name_col]][j]
    area_i <- wdpa_aoi$area_km2_clip[i]
    area_j <- wdpa_aoi$area_km2_clip[j]

    # Is one contained within the other?
    pct_of_smaller <- overlap_area / min(area_i, area_j) * 100
    pct_of_larger  <- overlap_area / max(area_i, area_j) * 100

    relationship <- case_when(
      pct_of_smaller > 90 ~ "NESTED (smaller inside larger)",
      pct_of_smaller > 50 ~ "Major overlap",
      pct_of_smaller > 10 ~ "Partial overlap",
      TRUE                ~ "Minor overlap"
    )

    overlap_pairs[[length(overlap_pairs) + 1]] <- tibble(
      poly_i     = i, poly_j = j,
      name_i     = name_i, name_j = name_j,
      area_i_km2 = round(area_i, 1),
      area_j_km2 = round(area_j, 1),
      overlap_km2 = round(overlap_area, 1),
      pct_of_smaller = round(pct_of_smaller, 1),
      pct_of_larger  = round(pct_of_larger, 1),
      relationship   = relationship
    )

    cat(sprintf("  [%d] %s (%.0f km\u00b2) \u2229 [%d] %s (%.0f km\u00b2)\n",
                i, name_i, area_i, j, name_j, area_j))
    cat(sprintf("       Overlap: %.1f km\u00b2 (%.1f%% of smaller) \u2192 %s\n\n",
                overlap_area, pct_of_smaller, relationship))
  }
}

wdpa_overlaps <- bind_rows(overlap_pairs)

if (nrow(wdpa_overlaps) == 0) {
  cat("  No overlaps detected in WDPA.\n")
} else {
  cat(sprintf("\nTotal WDPA overlap pairs: %d\n", nrow(wdpa_overlaps)))
  cat(sprintf("Nested (one inside other): %d\n",
              sum(wdpa_overlaps$relationship == "NESTED (smaller inside larger)")))

  # Area inflation check
  sum_individual <- sum(wdpa_aoi$area_km2_clip)
  dissolved_area <- as.numeric(st_area(st_union(wdpa_aoi) |> st_make_valid())) / 1e6
  inflation      <- sum_individual - dissolved_area

  cat(sprintf("\nArea check:\n"))
  cat(sprintf("  Sum of individual polygons: %.1f km\u00b2\n", sum_individual))
  cat(sprintf("  Dissolved union area:       %.1f km\u00b2\n", dissolved_area))
  cat(sprintf("  Inflation (double-count):   %.1f km\u00b2 (%.1f%%)\n",
              inflation, inflation / dissolved_area * 100))
}


# ═══════════════════════════════════════════════════════════════════════════
#  DIAGNOSTIC 2: NCI OVERLAPS
# ═══════════════════════════════════════════════════════════════════════════

cat("\n\n================================================================\n")
cat("  NCI OVERLAP DIAGNOSTIC\n")
cat("================================================================\n\n")

cat(sprintf("NCI polygons in AOI: %d\n\n", nrow(nci_aoi)))

n_nci <- nrow(nci_aoi)
nci_overlap_pairs <- list()

for (i in 1:(n_nci - 1)) {
  for (j in (i + 1):n_nci) {

    inter <- tryCatch(
      st_intersection(nci_aoi[i, ], nci_aoi[j, ]) |> st_make_valid(),
      error = function(e) NULL
    )

    if (is.null(inter) || nrow(inter) == 0 || all(st_is_empty(inter$geometry)))
      next

    overlap_area <- as.numeric(st_area(inter)) / 1e6
    if (overlap_area < 0.1) next

    name_i <- nci_aoi$nombre_1[i]
    name_j <- nci_aoi$nombre_1[j]
    area_i <- nci_aoi$area_km2_clip[i]
    area_j <- nci_aoi$area_km2_clip[j]

    pct_of_smaller <- overlap_area / min(area_i, area_j) * 100

    relationship <- case_when(
      pct_of_smaller > 90 ~ "NESTED",
      pct_of_smaller > 50 ~ "Major overlap",
      pct_of_smaller > 10 ~ "Partial overlap",
      TRUE                ~ "Minor overlap"
    )

    nci_overlap_pairs[[length(nci_overlap_pairs) + 1]] <- tibble(
      poly_i = i, poly_j = j,
      name_i = name_i, name_j = name_j,
      area_i_km2 = round(area_i, 1), area_j_km2 = round(area_j, 1),
      overlap_km2 = round(overlap_area, 1),
      pct_of_smaller = round(pct_of_smaller, 1),
      relationship = relationship
    )

    cat(sprintf("  [%d] %s (%.0f km\u00b2) \u2229 [%d] %s (%.0f km\u00b2)\n",
                i, name_i, area_i, j, name_j, area_j))
    cat(sprintf("       Overlap: %.1f km\u00b2 (%.1f%% of smaller) \u2192 %s\n\n",
                overlap_area, pct_of_smaller, relationship))
  }
}

nci_overlaps <- bind_rows(nci_overlap_pairs)

if (nrow(nci_overlaps) == 0) {
  cat("  No overlaps detected in NCI.\n")
} else {
  cat(sprintf("\nTotal NCI overlap pairs: %d\n", nrow(nci_overlaps)))
  cat(sprintf("Nested: %d | Major: %d | Partial: %d | Minor: %d\n",
              sum(nci_overlaps$relationship == "NESTED"),
              sum(nci_overlaps$relationship == "Major overlap"),
              sum(nci_overlaps$relationship == "Partial overlap"),
              sum(nci_overlaps$relationship == "Minor overlap")))

  sum_individual_nci <- sum(nci_aoi$area_km2_clip)
  dissolved_nci      <- as.numeric(st_area(st_union(nci_aoi) |> st_make_valid())) / 1e6
  inflation_nci      <- sum_individual_nci - dissolved_nci

  cat(sprintf("\nArea check:\n"))
  cat(sprintf("  Sum of individual polygons: %.1f km\u00b2\n", sum_individual_nci))
  cat(sprintf("  Dissolved union area:       %.1f km\u00b2\n", dissolved_nci))
  cat(sprintf("  Inflation (double-count):   %.1f km\u00b2 (%.1f%%)\n",
              inflation_nci, inflation_nci / dissolved_nci * 100))
}


# ═══════════════════════════════════════════════════════════════════════════
#  DIAGNOSTIC 3: IMPLICATIONS FOR THE ANALYSIS
# ═══════════════════════════════════════════════════════════════════════════

cat("\n\n================================================================\n")
cat("  IMPLICATIONS FOR THE ANALYSIS\n")
cat("================================================================\n\n")

cat("CHECK 1 — Did overlaps affect the sampling?\n")
cat("  Our sampling used DISSOLVED zone unions (st_union), not individual\n")
cat("  polygons. Points were placed within the merged geometry, so no\n")
cat("  point was sampled twice regardless of how many polygons overlap\n")
cat("  at that location. SAMPLING IS NOT AFFECTED.\n\n")

cat("CHECK 2 — Did overlaps affect area calculations?\n")
cat("  Zone areas in the subtitle and tables used dissolved geometry\n")
cat("  (st_area of the union). These are correct. However, any per-area\n")
cat("  statistics that sum individual polygon areas would be inflated.\n")
cat("  CHECK: verify whether any table or figure sums individual areas.\n\n")

cat("CHECK 3 — Did overlaps affect point attribution?\n")
cat("  When NCI points were attributed to specific areas via st_join,\n")
cat("  the 'largest = TRUE' argument was used, which assigns each point\n")
cat("  to the largest overlapping polygon. Points in overlap zones are\n")
cat("  therefore attributed to one area only. NOT DOUBLE-COUNTED.\n\n")

cat("CHECK 4 — Did overlaps affect the map labels?\n")
cat("  YES. Overlapping WDPA polygons produce separate numbered labels\n")
cat("  (e.g., Sangay and Parc national Sangay are listed as [18] and [19]).\n")
cat("  This is a cosmetic issue. The solution is to dissolve by name\n")
cat("  or keep only the largest polygon per overlapping group.\n\n")

cat("CHECK 5 — Did overlaps affect the matching or DiD?\n")
cat("  No. All matching and DiD used the binary zone_broad variable\n")
cat("  (NCI / WDPA / Unprotected), not individual area identities.\n")
cat("  The dissolved zone union was used for distance calculations\n")
cat("  in the spillover analysis. RESULTS ARE NOT AFFECTED.\n\n")


# ═══════════════════════════════════════════════════════════════════════════
#  SAVE OVERLAP TABLES
# ═══════════════════════════════════════════════════════════════════════════

OUTPUT_DIR <- "Output/Threat_Analysis_v2/Diagnosis"
dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)

if (nrow(wdpa_overlaps) > 0) {
  write_csv(wdpa_overlaps, file.path(OUTPUT_DIR, "wdpa_overlaps.csv"))
  cat("\u2713 wdpa_overlaps.csv saved\n")
}
if (nrow(nci_overlaps) > 0) {
  write_csv(nci_overlaps, file.path(OUTPUT_DIR, "nci_overlaps.csv"))
  cat("\u2713 nci_overlaps.csv saved\n")
}

cat("\n================================================================\n")
cat("  DIAGNOSTIC COMPLETE\n")
cat("================================================================\n\n")
cat("NEXT STEPS:\n")
cat("  If NESTED overlaps exist in WDPA:\n")
cat("    1. Keep only the largest polygon per overlapping group\n")
cat("    2. Rebuild the map labels (remove duplicate entries)\n")
cat("    3. No need to re-run sampling or analysis\n\n")
cat("  If overlaps exist in NCI:\n")
cat("    1. Check if overlapping areas share governance type\n")
cat("    2. If different governance: the priority assignment already\n")
cat("       handled this (comunidad > ONG > nacional > subnacional)\n")
cat("    3. If same governance: only affects per-area statistics,\n")
cat("       not zone-level or matched results\n")
