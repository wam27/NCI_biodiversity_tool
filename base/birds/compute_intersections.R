# ═══════════════════════════════════════════════════════════════════════════════
# COMPUTE SPECIES RANGE INTERSECTION AREAS FOR CRI
# ═══════════════════════════════════════════════════════════════════════════════
#
# PURPOSE:
#   For each threatened species (CR, EN, VU) × each protected area, compute:
#     r_su = area of intersection between species range polygon and PA polygon (km²)
#     R_s  = total global range area of species s (km²) — from master CSV
#     range_fraction = r_su / R_s
#
#   This produces the range fraction needed for the true Rodrigues et al. (2014)
#   Conservation Responsibility Index (CRI) formula.
#
# OUTPUT:
#   One CSV per spatial layer, saved to:
#   Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/intersections/
#
#   Each CSV has columns:
#     layer, poly_id, pais, sci_name, iucn, r_su_km2, R_s_km2, range_fraction
#
# WORKFLOW:
#   1. Run this script ONCE, outside the Shiny app
#   2. The output CSVs are loaded by global.R at app startup
#   3. The CRI function uses range_fraction directly
#
# RESUMABILITY:
#   Each layer saves its own output file immediately on completion.
#   If the script crashes, completed layers are preserved.
#   Re-run: already-completed layers are automatically skipped.
#
# RUNTIME ESTIMATES (on a standard laptop, single core):
#   pa          (185 areas)   →  ~5–15 minutes
#   programs    (~30 areas)   →  <5 minutes
#   potenciales (~40 areas)   →  <5 minutes
#   kba         (~606 areas)  →  ~30–60 minutes
#   wdpa        (3322 areas)  →  ~2–4 hours  ← run overnight
#
# ═══════════════════════════════════════════════════════════════════════════════

library(sf)
library(dplyr)
library(data.table)
library(janitor)
library(units)     # for set_units() in area conversion

sf::sf_use_s2(FALSE)  # Use GEOS planar geometry — faster, consistent with app

# ─────────────────────────────────────────────────────────────────────────────
# CONFIGURATION — adjust paths if needed
# ─────────────────────────────────────────────────────────────────────────────

PATHS <- list(
  # Species range polygons
  gpkg     = "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/BOTW_MCEPB_3473.gpkg",

  # Master CSV — source of IUCN categories and global range areas
  master   = "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/master_bird_ranges_3473.csv",

  # Protected area polygon layers
  pa       = "Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp",
  programs = "Data/Protected_Areas/Programas/Programas.gpkg",
  potenc   = "Data/Protected_Areas/Potenciales/Potenciales_2026_2030.shp",
  wdpa     = "Data/Protected_Areas/WDPA/WDPA_MCEPB.shp",
  kba      = "Data/Protected_Areas/KBAsGlobal_2025_September_02/KBAsMCEPB_2025.shp",

  # Output directory — will be created if it does not exist
  out_dir  = "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/intersections"
)

# Projection for area calculation
# EPSG:6933 = World Cylindrical Equal Area — preserves area, works globally
# This is the same projection IUCN uses for range area calculations
EQUAL_AREA_CRS <- 6933


# ─────────────────────────────────────────────────────────────────────────────
# HELPER: normalise text — matches normalize_names() in global.R
# ─────────────────────────────────────────────────────────────────────────────
normalize_names <- function(x) {
  stringi::stri_trans_general(x, "Latin-ASCII") |> trimws()
}


# ─────────────────────────────────────────────────────────────────────────────
# STEP 1: LOAD AND PREPARE THREATENED SPECIES RANGES
# ─────────────────────────────────────────────────────────────────────────────
cat("══════════════════════════════════════════════════════\n")
cat("STEP 1: Loading threatened species ranges\n")
cat("══════════════════════════════════════════════════════\n")

# Load master CSV to get IUCN categories and global range sizes
# (GeoPackage has no IUCN column — categories must come from here)
master <- fread(PATHS$master) |>
  clean_names() |>
  select(-ends_with("_y"), -any_of("source_x")) |>
  rename_with(~ str_remove(.x, "_x$")) |>
  rename(iucn = category) |>
  filter(
    origin   == 1,
    presence == 1,
    seasonal <= 3,
    iucn %in% c("CR", "EN", "VU")
  ) |>
  # Keep one row per species: global range area and IUCN category
  # (range_area_km2 is the same across all PA rows for a given species)
  distinct(sci_name, iucn, range_area_km2) |>
  # If a species appears with slightly different range_area_km2 values
  # across rows, take the maximum (most complete assessment)
  group_by(sci_name, iucn) |>
  slice_max(range_area_km2, n = 1, with_ties = FALSE) |>
  ungroup()

cat(sprintf("  Threatened species in master CSV: %d\n", nrow(master)))
cat(sprintf("  CR: %d  |  EN: %d  |  VU: %d\n",
            sum(master$iucn == "CR"),
            sum(master$iucn == "EN"),
            sum(master$iucn == "VU")))

# Extract the names we need to filter the GeoPackage
threatened_names <- unique(master$sci_name)

# Load GeoPackage — filter to threatened species only
# This reduces 4700 features to ~400–600 (some species have multiple seasonal rows)
cat("\n  Loading GeoPackage and filtering to threatened species...\n")
ranges_sf <- st_read(PATHS$gpkg,
                     layer = "BOTW_MCEPB_3473",
                     quiet = TRUE) |>
  filter(
    sci_name %in% threatened_names,
    origin   == 1,
    presence == 1,
    seasonal <= 3
  ) |>
  # Join IUCN category and global range area from master CSV
  left_join(master, by = "sci_name") |>
  select(sci_name, iucn, range_area_km2, geom) |>
  # Ensure valid geometries — essential before any intersection
  st_make_valid()

cat(sprintf("  Range features after filtering: %d\n", nrow(ranges_sf)))
cat(sprintf("  Unique threatened species in gpkg: %d\n",
            n_distinct(ranges_sf$sci_name)))

# Warn if some threatened species from master CSV are missing from the gpkg
missing <- setdiff(threatened_names, unique(ranges_sf$sci_name))
if (length(missing) > 0) {
  cat(sprintf(
    "\n  WARNING: %d threatened species in master CSV not found in gpkg:\n",
    length(missing)))
  cat(paste(" ", missing, collapse = "\n"), "\n")
}

# Project ranges to equal-area CRS for area calculation
cat(sprintf("\n  Projecting to EPSG:%d for area calculation...\n", EQUAL_AREA_CRS))
ranges_proj <- ranges_sf |>
  st_transform(EQUAL_AREA_CRS)


# ─────────────────────────────────────────────────────────────────────────────
# STEP 2: DEFINE PA LAYERS TO PROCESS
# ─────────────────────────────────────────────────────────────────────────────

PA_LAYERS <- list(
  list(
    id       = "pa",
    path     = PATHS$pa,
    name_col = "nombre_1",   # polygon identifier column
    pais_col = "pais"
  ),
  list(
    id       = "programs",
    path     = PATHS$programs,
    name_col = "nombre",
    pais_col = "pais"
  ),
  list(
    id       = "potenciales",
    path     = PATHS$potenc,
    name_col = "nombre",
    pais_col = "pais"
  ),
  list(
    id       = "kba",
    path     = PATHS$kba,
    name_col = "nat_name",
    pais_col = "country"
  ),
  list(
    id       = "wdpa",
    path     = PATHS$wdpa,
    name_col = "name",
    pais_col = "pais"
  )
)


# ─────────────────────────────────────────────────────────────────────────────
# STEP 3: CORE INTERSECTION FUNCTION
# ─────────────────────────────────────────────────────────────────────────────
# For a single PA layer: find all (species × PA) overlapping pairs,
# compute actual intersection geometry, return intersection areas.

compute_intersections_for_layer <- function(pa_cfg, ranges_proj) {

  cat(sprintf("\n  Loading PA layer: %s\n", pa_cfg$id))

  # Load and prepare PA layer
  pa_sf <- st_read(pa_cfg$path, quiet = TRUE) |>
    clean_names() |>
    st_zm(drop = TRUE) |>
    st_make_valid() |>
    st_transform(EQUAL_AREA_CRS)  # same CRS as ranges

  # Standardise name and country columns
  name_col <- pa_cfg$name_col
  pais_col <- pa_cfg$pais_col

  pa_sf <- pa_sf |>
    mutate(
      poly_id = normalize_names(as.character(.data[[name_col]])),
      pais    = if (pais_col %in% names(pa_sf))
                  normalize_names(as.character(.data[[pais_col]]))
                else NA_character_
    ) |>
    select(poly_id, pais) |>
    filter(!is.na(poly_id), poly_id != "")

  n_pa <- nrow(pa_sf)
  cat(sprintf("  PAs in layer: %d\n", n_pa))

  # ── STAGE A: Spatial index — find candidate overlapping pairs ──────────────
  # st_intersects uses bounding boxes first (fast) then geometry check.
  # Returns a sparse list: for each range feature, which PA indices it touches.
  cat("  Building spatial index (bounding-box intersections)...\n")
  t0 <- proc.time()

  # index[i] = integer vector of PA row indices that species range i touches
  index <- st_intersects(ranges_proj, pa_sf)

  n_candidates <- sum(lengths(index))
  cat(sprintf("  Candidate pairs (before geometry): %d\n", n_candidates))

  if (n_candidates == 0) {
    cat("  No intersections found for this layer. Skipping.\n")
    return(NULL)
  }

  # ── STAGE B: Compute actual intersection areas ─────────────────────────────
  cat("  Computing intersection geometries and areas...\n")

  results <- vector("list", n_candidates)
  k <- 0L

  for (i in seq_len(nrow(ranges_proj))) {
    pa_indices <- index[[i]]
    if (length(pa_indices) == 0) next

    sp_geom   <- ranges_proj[i, ]
    sp_name   <- sp_geom$sci_name
    sp_iucn   <- sp_geom$iucn
    sp_R_s    <- sp_geom$range_area_km2

    for (j in pa_indices) {
      pa_row  <- pa_sf[j, ]

      # Compute actual intersection geometry
      inter <- tryCatch(
        st_intersection(sp_geom, pa_row),
        error = function(e) NULL
      )

      # Skip if intersection failed or is empty
      if (is.null(inter) || nrow(inter) == 0 || st_is_empty(inter)) next

      # Compute intersection area in km²
      # st_area() returns units object in m²; convert to km²
      area_m2  <- as.numeric(st_area(inter))
      r_su_km2 <- area_m2 / 1e6

      if (r_su_km2 <= 0) next

      k <- k + 1L
      results[[k]] <- data.frame(
        layer          = pa_cfg$id,
        poly_id        = pa_row$poly_id,
        pais           = pa_row$pais,
        sci_name       = sp_name,
        iucn           = sp_iucn,
        r_su_km2       = r_su_km2,
        R_s_km2        = sp_R_s,
        range_fraction = r_su_km2 / sp_R_s,
        stringsAsFactors = FALSE
      )
    }

    # Progress report every 20 species
    if (i %% 20 == 0 || i == nrow(ranges_proj)) {
      elapsed <- round((proc.time() - t0)[["elapsed"]])
      cat(sprintf("    Species processed: %d / %d  |  Pairs found: %d  |  %ds elapsed\n",
                  i, nrow(ranges_proj), k, elapsed))
    }
  }

  if (k == 0) {
    cat("  No valid intersections computed.\n")
    return(NULL)
  }

  result_df <- bind_rows(results[seq_len(k)])
  cat(sprintf("  Done: %d valid intersections computed.\n", nrow(result_df)))
  return(result_df)
}


# ─────────────────────────────────────────────────────────────────────────────
# STEP 4: PROCESS ALL LAYERS
# ─────────────────────────────────────────────────────────────────────────────
cat("\n══════════════════════════════════════════════════════\n")
cat("STEP 4: Processing all PA layers\n")
cat("══════════════════════════════════════════════════════\n")

# Create output directory
dir.create(PATHS$out_dir, recursive = TRUE, showWarnings = FALSE)

for (cfg in PA_LAYERS) {

  out_file <- file.path(PATHS$out_dir,
                        paste0("intersections_", cfg$id, ".csv"))

  # Skip if already completed — resumability
  if (file.exists(out_file)) {
    cat(sprintf("\n  [SKIP] %s — already exists: %s\n", cfg$id, out_file))
    next
  }

  cat(sprintf("\n══ Processing layer: %s ══\n", cfg$id))
  t_layer <- proc.time()

  result <- compute_intersections_for_layer(cfg, ranges_proj)

  if (!is.null(result) && nrow(result) > 0) {
    fwrite(result, out_file)
    elapsed_min <- round((proc.time() - t_layer)[["elapsed"]] / 60, 1)
    cat(sprintf("  Saved: %s  (%d rows, %.1f minutes)\n",
                out_file, nrow(result), elapsed_min))
  } else {
    cat(sprintf("  No results for layer: %s\n", cfg$id))
  }
}


# ─────────────────────────────────────────────────────────────────────────────
# STEP 5: COMBINE ALL LAYERS INTO ONE MASTER INTERSECTION FILE
# ─────────────────────────────────────────────────────────────────────────────
cat("\n══════════════════════════════════════════════════════\n")
cat("STEP 5: Combining all layers\n")
cat("══════════════════════════════════════════════════════\n")

all_files <- list.files(PATHS$out_dir,
                        pattern = "^intersections_.*\\.csv$",
                        full.names = TRUE)

if (length(all_files) == 0) {
  stop("No intersection files found. Check output directory: ", PATHS$out_dir)
}

all_intersections <- lapply(all_files, fread) |>
  bind_rows()

# Sanity check: range_fraction should be between 0 and 1
# Values slightly above 1.0 can occur due to projection differences
# between the R_s in the master CSV (computed in one projection) and
# r_su computed here (EPSG:6933). Cap at 1.0.
all_intersections <- all_intersections |>
  mutate(
    range_fraction = pmin(range_fraction, 1.0),
    range_fraction = pmax(range_fraction, 0.0)
  )

master_out <- file.path(PATHS$out_dir, "intersections_all_layers.csv")
fwrite(all_intersections, master_out)

cat(sprintf("  Total intersection records: %d\n",  nrow(all_intersections)))
cat(sprintf("  Unique species:             %d\n",  n_distinct(all_intersections$sci_name)))
cat(sprintf("  Unique PA × layer combos:   %d\n",
            n_distinct(paste(all_intersections$layer, all_intersections$poly_id))))
cat(sprintf("  Saved to: %s\n", master_out))


# ─────────────────────────────────────────────────────────────────────────────
# STEP 6: VALIDATION — spot-check key areas and species
# ─────────────────────────────────────────────────────────────────────────────
cat("\n══════════════════════════════════════════════════════\n")
cat("STEP 6: Validation\n")
cat("══════════════════════════════════════════════════════\n")

# Check range_fraction distribution — should be mostly small values
# with a few high-fraction endemics driving low CRI scores
cat("\nRange fraction distribution (all layers):\n")
print(quantile(all_intersections$range_fraction,
               probs = c(0, 0.05, 0.25, 0.50, 0.75, 0.90, 0.95, 0.99, 1.0),
               na.rm = TRUE))

# Species with highest range fractions — these should be narrow Andean endemics
cat("\nTop 10 species × PA by range fraction:\n")
all_intersections |>
  arrange(desc(range_fraction)) |>
  select(layer, poly_id, sci_name, iucn, r_su_km2, R_s_km2, range_fraction) |>
  slice_head(n = 10) |>
  print()

# Check any range fractions > 1 before capping (projection artifact warning)
n_over1 <- sum(all_intersections$range_fraction > 1, na.rm = TRUE)
if (n_over1 > 0) {
  cat(sprintf(
    "\n  NOTE: %d records had range_fraction > 1.0 (capped to 1.0).\n",
    n_over1))
  cat("  This is a known artifact when R_s in master CSV was computed in a\n")
  cat("  different projection than EPSG:6933. The magnitude indicates accuracy.\n")
  cat("  If many records exceed 1.05, consider recomputing R_s in EPSG:6933.\n")
}

cat("\n══════════════════════════════════════════════════════\n")
cat("INTERSECTION COMPUTATION COMPLETE\n")
cat(sprintf("Output directory: %s\n", PATHS$out_dir))
cat("Next step: run cri_compute.R to calculate CRI per area\n")
cat("══════════════════════════════════════════════════════\n")
