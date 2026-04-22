# ═══════════════════════════════════════════════════════════════════════════════
# COMPUTE SPECIES RANGE INTERSECTION AREAS FOR CRI
# ═══════════════════════════════════════════════════════════════════════════════
#
# Each protected area receives two identifiers:
#
#   area_code  — unique primary key: LAYERPREFIX_ROWINDEX  e.g. "PA_0042"
#                Stable across runs (based on shapefile row order).
#                Use this for ALL joins.
#
#   poly_id    — human-readable name. Display only.
#                NOT guaranteed unique: some areas share names.
#
# OUTPUT:
#   intersections/pa_lookup.csv            — area_code ↔ poly_id reference table
#   intersections/intersections_[layer].csv — one file per layer
#   intersections/intersections_all_layers.csv — combined master file
#
# ═══════════════════════════════════════════════════════════════════════════════

library(sf)
library(dplyr)
library(data.table)
library(janitor)
library(stringi)
library(stringr)

sf::sf_use_s2(FALSE)

# ─────────────────────────────────────────────────────────────────────────────
# CONFIGURATION
# ─────────────────────────────────────────────────────────────────────────────
PATHS <- list(
  gpkg     = "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/BOTW_MCEPB_3473.gpkg",
  master   = "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/master_bird_ranges_3473.csv",
  pa       = "Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp",
  programs = "Data/Protected_Areas/Programas/Programas.gpkg",
  potenc   = "Data/Protected_Areas/Potenciales/Potenciales_2026_2030.shp",
  wdpa     = "Data/Protected_Areas/WDPA/WDPA_MCEPB.shp",
  kba      = "Data/Protected_Areas/KBAsGlobal_2025_September_02/KBAsMCEPB_2025.shp",
  out_dir  = "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/intersections"
)

EQUAL_AREA_CRS <- 6933

# Short uppercase prefixes — appear in every area_code
LAYER_PREFIX <- c(
  pa          = "PA",
  programs    = "PRG",
  potenciales = "POT",
  kba         = "KBA",
  wdpa        = "WDPA"
)


# ─────────────────────────────────────────────────────────────────────────────
# HELPERS
# ─────────────────────────────────────────────────────────────────────────────
normalize_names <- function(x) {
  stringi::stri_trans_general(as.character(x), "Latin-ASCII") |> trimws()
}

# Row index → zero-padded code: row 42, prefix "PA" → "PA_0042"
# 4-digit padding handles up to 9999 features per layer.
# WDPA has 3322 features so 4 digits is sufficient.
make_area_code <- function(prefix, row_index) {
  paste0(prefix, "_", formatC(row_index, width = 4, flag = "0"))
}


# ─────────────────────────────────────────────────────────────────────────────
# STEP 1: LOAD THREATENED SPECIES RANGES
# ─────────────────────────────────────────────────────────────────────────────
cat("══════════════════════════════════════════════════════\n")
cat("STEP 1: Loading threatened species ranges\n")
cat("══════════════════════════════════════════════════════\n")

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
  distinct(sci_name, iucn, range_area_km2) |>
  group_by(sci_name, iucn) |>
  slice_max(range_area_km2, n = 1, with_ties = FALSE) |>
  ungroup()

cat(sprintf("  Threatened species: %d  (CR: %d | EN: %d | VU: %d)\n",
            nrow(master),
            sum(master$iucn == "CR"),
            sum(master$iucn == "EN"),
            sum(master$iucn == "VU")))

threatened_names <- unique(master$sci_name)

cat("  Loading GeoPackage...\n")
ranges_sf <- st_read(PATHS$gpkg, layer = "BOTW_MCEPB_3473", quiet = TRUE) |>
  filter(
    sci_name %in% threatened_names,
    origin   == 1,
    presence == 1,
    seasonal <= 3
  ) |>
  left_join(master, by = "sci_name") |>
  select(sci_name, iucn, range_area_km2, geom) |>
  st_make_valid()

cat(sprintf("  Range features: %d\n", nrow(ranges_sf)))

missing <- setdiff(threatened_names, unique(ranges_sf$sci_name))
if (length(missing) > 0) {
  cat(sprintf("  WARNING: %d species missing from gpkg:\n", length(missing)))
  cat(paste(" ", missing, collapse = "\n"), "\n")
}

cat(sprintf("  Projecting to EPSG:%d...\n", EQUAL_AREA_CRS))
ranges_proj <- st_transform(ranges_sf, EQUAL_AREA_CRS)


# ─────────────────────────────────────────────────────────────────────────────
# STEP 2: DEFINE PA LAYERS
# ─────────────────────────────────────────────────────────────────────────────
PA_LAYERS <- list(
  list(id = "pa",          path = PATHS$pa,       name_col = "nombre_1",  pais_col = "pais"),
  list(id = "programs",    path = PATHS$programs,  name_col = "nombre",    pais_col = "pais"),
  list(id = "potenciales", path = PATHS$potenc,    name_col = "nombre",    pais_col = "pais"),
  list(id = "kba",         path = PATHS$kba,       name_col = "nat_name",  pais_col = "country"),
  list(id = "wdpa",        path = PATHS$wdpa,      name_col = "name",      pais_col = "pais")
)


# ─────────────────────────────────────────────────────────────────────────────
# STEP 3: BUILD AND SAVE PA LOOKUP TABLE
# ─────────────────────────────────────────────────────────────────────────────
# This table is the reference for area_code ↔ poly_id across all layers.
# Load it in global.R so the app can always resolve names from codes.
# ─────────────────────────────────────────────────────────────────────────────
cat("\n══════════════════════════════════════════════════════\n")
cat("STEP 3: Building PA lookup table\n")
cat("══════════════════════════════════════════════════════\n")

dir.create(PATHS$out_dir, recursive = TRUE, showWarnings = FALSE)

pa_lookup_list <- list()

for (cfg in PA_LAYERS) {
  
  prefix <- LAYER_PREFIX[[cfg$id]]
  
  # Read geometry only to get row count and name/pais columns
  # No need for spatial operations here
  pa_raw <- st_read(cfg$path, quiet = TRUE) |>
    clean_names() |>
    st_drop_geometry()
  
  n_rows <- nrow(pa_raw)
  
  pa_lookup_list[[cfg$id]] <- tibble(
    area_code = make_area_code(prefix, seq_len(n_rows)),
    layer     = cfg$id,
    poly_id   = normalize_names(pa_raw[[cfg$name_col]]),
    pais      = if (cfg$pais_col %in% names(pa_raw))
      normalize_names(pa_raw[[cfg$pais_col]])
    else NA_character_
  )
  
  # Diagnostic: flag duplicate names within this layer
  dup_names <- pa_lookup_list[[cfg$id]] |>
    filter(duplicated(poly_id) | duplicated(poly_id, fromLast = TRUE)) |>
    pull(poly_id) |>
    unique()
  
  if (length(dup_names) > 0) {
    cat(sprintf(
      "  [%s] %d areas have non-unique names — area_code disambiguates them:\n",
      cfg$id, length(dup_names)))
    # Show the full lookup rows for duplicates so you can inspect them
    pa_lookup_list[[cfg$id]] |>
      filter(poly_id %in% dup_names) |>
      arrange(poly_id) |>
      print(n = Inf)
  } else {
    cat(sprintf("  [%s] %d areas — all poly_id values unique.\n",
                cfg$id, n_rows))
  }
}

pa_lookup <- bind_rows(pa_lookup_list)

# Final check: area_code must be globally unique
stopifnot(
  "area_code values are not globally unique — check LAYER_PREFIX settings" =
    !any(duplicated(pa_lookup$area_code))
)

lookup_file <- file.path(PATHS$out_dir, "pa_lookup.csv")
fwrite(pa_lookup, lookup_file)
cat(sprintf("\n  Saved: %s\n", lookup_file))
cat(sprintf("  Total: %d areas across %d layers\n",
            nrow(pa_lookup), n_distinct(pa_lookup$layer)))


# ─────────────────────────────────────────────────────────────────────────────
# STEP 4: INTERSECTION FUNCTION
# ─────────────────────────────────────────────────────────────────────────────
compute_intersections_for_layer <- function(cfg, ranges_proj) {
  
  cat(sprintf("\n  Loading: %s\n", cfg$id))
  prefix <- LAYER_PREFIX[[cfg$id]]
  
  pa_sf <- st_read(cfg$path, quiet = TRUE) |>
    clean_names() |>
    st_zm(drop = TRUE) |>
    st_make_valid() |>
    st_transform(EQUAL_AREA_CRS) |>
    mutate(
      # Row index assigned before any filtering — matches pa_lookup exactly
      area_code = make_area_code(prefix, seq_len(nrow(pick(everything())))),
      poly_id   = normalize_names(.data[[cfg$name_col]]),
      pais      = if (cfg$pais_col %in% names(pick(everything())))
        normalize_names(.data[[cfg$pais_col]])
      else NA_character_
    ) |>
    select(area_code, poly_id, pais)
  
  cat(sprintf("  PAs: %d\n", nrow(pa_sf)))
  
  cat("  Spatial index...\n")
  t0 <- proc.time()
  index <- st_intersects(ranges_proj, pa_sf)
  cat(sprintf("  Candidate pairs: %d\n", sum(lengths(index))))
  
  if (sum(lengths(index)) == 0) {
    cat("  No intersections found.\n")
    return(NULL)
  }
  
  cat("  Computing areas...\n")
  results <- vector("list", sum(lengths(index)))
  k <- 0L
  
  for (i in seq_len(nrow(ranges_proj))) {
    pa_indices <- index[[i]]
    if (length(pa_indices) == 0) next
    
    sp_geom <- ranges_proj[i, ]
    
    for (j in pa_indices) {
      pa_row <- pa_sf[j, ]
      
      inter <- tryCatch(
        st_intersection(sp_geom, pa_row),
        error = function(e) NULL
      )
      
      if (is.null(inter) || nrow(inter) == 0 || all(st_is_empty(inter))) next
      
      r_su_km2 <- as.numeric(st_area(inter)) / 1e6
      if (r_su_km2 <= 0) next
      
      k <- k + 1L
      results[[k]] <- data.frame(
        area_code      = pa_row$area_code,
        layer          = cfg$id,
        poly_id        = pa_row$poly_id,
        pais           = pa_row$pais,
        sci_name       = sp_geom$sci_name,
        iucn           = sp_geom$iucn,
        r_su_km2       = r_su_km2,
        R_s_km2        = sp_geom$range_area_km2,
        range_fraction = pmin(r_su_km2 / sp_geom$range_area_km2, 1.0),
        stringsAsFactors = FALSE
      )
    }
    
    if (i %% 20 == 0 || i == nrow(ranges_proj)) {
      cat(sprintf("    %d / %d species  |  %d pairs  |  %ds\n",
                  i, nrow(ranges_proj), k,
                  round((proc.time() - t0)[["elapsed"]])))
    }
  }
  
  if (k == 0) return(NULL)
  bind_rows(results[seq_len(k)])
}


# ─────────────────────────────────────────────────────────────────────────────
# STEP 5: PROCESS ALL LAYERS
# ─────────────────────────────────────────────────────────────────────────────
cat("\n══════════════════════════════════════════════════════\n")
cat("STEP 5: Processing layers\n")
cat("══════════════════════════════════════════════════════\n")

for (cfg in PA_LAYERS) {
  
  out_file <- file.path(PATHS$out_dir,
                        paste0("intersections_", cfg$id, ".csv"))
  
  if (file.exists(out_file)) {
    cat(sprintf("\n  [SKIP] %s — output exists.\n", cfg$id))
    next
  }
  
  cat(sprintf("\n══ %s ══\n", cfg$id))
  t0 <- proc.time()
  
  result <- compute_intersections_for_layer(cfg, ranges_proj)
  
  if (!is.null(result) && nrow(result) > 0) {
    fwrite(result, out_file)
    cat(sprintf("  Saved: %s  (%d rows, %.1f min)\n",
                out_file, nrow(result),
                round((proc.time() - t0)[["elapsed"]] / 60, 1)))
  } else {
    cat(sprintf("  No output: %s\n", cfg$id))
  }
}


# ─────────────────────────────────────────────────────────────────────────────
# STEP 6: COMBINE
# ─────────────────────────────────────────────────────────────────────────────
cat("\n══════════════════════════════════════════════════════\n")
cat("STEP 6: Combining all layers\n")
cat("══════════════════════════════════════════════════════\n")

all_files <- list.files(PATHS$out_dir,
                        pattern = "^intersections_.*\\.csv$",
                        full.names = TRUE)

all_inter <- lapply(all_files, fread) |>
  bind_rows() |>
  mutate(range_fraction = pmin(pmax(range_fraction, 0), 1))

master_out <- file.path(PATHS$out_dir, "intersections_all_layers.csv")
fwrite(all_inter, master_out)

cat(sprintf("  Records:         %d\n", nrow(all_inter)))
cat(sprintf("  Unique species:  %d\n", n_distinct(all_inter$sci_name)))
cat(sprintf("  Unique areas:    %d\n", n_distinct(all_inter$area_code)))

# Verify no area_code appears with two different poly_id values
# (would indicate a row-order mismatch between lookup and intersection steps)
code_name_check <- all_inter |>
  distinct(area_code, poly_id) |>
  group_by(area_code) |>
  filter(n() > 1)

if (nrow(code_name_check) > 0) {
  cat("\n  WARNING: some area_codes map to multiple poly_id values.\n")
  cat("  This means the shapefile row order changed between Step 3 and Step 5.\n")
  cat("  Re-run the full script from scratch to rebuild the lookup table.\n")
  print(code_name_check)
} else {
  cat("  area_code ↔ poly_id mapping is consistent. Joins are safe.\n")
}

cat(sprintf("  Saved: %s\n", master_out))
cat("\n══ COMPLETE ══\n")
cat("Next step: run cri_compute.R\n")