# ═══════════════════════════════════════════════════════════════════════════════
# COMPUTE SPECIES RANGE INTERSECTION AREAS FOR CRI
# ═══════════════════════════════════════════════════════════════════════════════
#
# PREREQUISITE:
#   rsum_enriched must exist in the environment — produced by:
#     RANGES_MULTI → enrich_richness_summary
#   It provides the threatened species list, IUCN categories, and global range
#   sizes directly, replacing the master CSV dependency.
#
# Each protected area uses area_code as its unique identifier.
# area_code must already be assigned to each PA layer (done when reading AOI files).
#
# OUTPUT:
#   intersections/intersections_[layer].csv — one file per layer
#   intersections/intersections_all_layers.csv — combined master file
#
# ═══════════════════════════════════════════════════════════════════════════════

library(sf)
library(dplyr)
library(data.table)
library(tidyr)

sf::sf_use_s2(FALSE)

# ─────────────────────────────────────────────────────────────────────────────
# CONFIGURATION
# ─────────────────────────────────────────────────────────────────────────────
PATHS <- list(
  gpkg     = "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/BOTW_MCEPB_3473.gpkg",
  pa       = "Data/Protected_Areas/NCI_CA/202510_NCI_UdC_clean.gpkg",
  programs = "Data/Protected_Areas/Programas/Programas_clean.gpkg",
  potenc   = "Data/Protected_Areas/Potenciales/Potenciales_2026_2030_clean.gpkg",
  wdpa     = "Data/Protected_Areas/WDPA/WDPA_MCEPB_clean.gpkg",
  kba      = "Data/Protected_Areas/KBAsGlobal_2025_September_02/KBAsMCEPB_2025_clean.gpkg",
  out_dir  = "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/intersections"
)

EQUAL_AREA_CRS <- 6933

dir.create(PATHS$out_dir, recursive = TRUE, showWarnings = FALSE)


# ─────────────────────────────────────────────────────────────────────────────
# STEP 1: EXTRACT THREATENED SPECIES FROM rsum_enriched
# ─────────────────────────────────────────────────────────────────────────────
cat("══════════════════════════════════════════════════════\n")
cat("STEP 1: Extracting threatened species from rsum_enriched\n")
cat("══════════════════════════════════════════════════════\n")

if (!exists("rsum_enriched")) {
  stop(paste(
    "rsum_enriched not found in environment.",
    "Run RANGES_MULTI and enrich_richness_summary first."
  ))
}

# Expand the list-columns to get one row per area x species,
# filter to threatened only, then collapse to one row per species
# with their IUCN category and global range size
threatened_spp <- rsum_enriched |>
  dplyr::select(area_code, sci_names_list, category_list, range_km2_list) |>
  tidyr::unnest(cols = c(sci_names_list, category_list, range_km2_list)) |>
  rename(
    sci_name       = sci_names_list,
    iucn           = category_list,
    range_area_km2 = range_km2_list
  ) |>
  filter(
    iucn %in% c("CR", "EN", "VU"),
    !is.na(sci_name),
    !is.na(range_area_km2),
    range_area_km2 > 0
  ) |>
  distinct(sci_name, iucn, range_area_km2) |>
  group_by(sci_name, iucn) |>
  slice_max(range_area_km2, n = 1, with_ties = FALSE) |>
  ungroup()

cat(sprintf("  Threatened species: %d  (CR: %d | EN: %d | VU: %d)\n",
            nrow(threatened_spp),
            sum(threatened_spp$iucn == "CR"),
            sum(threatened_spp$iucn == "EN"),
            sum(threatened_spp$iucn == "VU")))

threatened_names <- unique(threatened_spp$sci_name)


# ─────────────────────────────────────────────────────────────────────────────
# STEP 2: LOAD AND FILTER SPECIES RANGE POLYGONS
# ─────────────────────────────────────────────────────────────────────────────
cat("\n══════════════════════════════════════════════════════\n")
cat("STEP 2: Loading threatened species range polygons\n")
cat("══════════════════════════════════════════════════════\n")

ranges_sf <- st_read(PATHS$gpkg, layer = "BOTW_MCEPB_3473", quiet = TRUE) |>
  filter(
    sci_name %in% threatened_names,
    origin   == 1,
    presence == 1,
    seasonal <= 3
  ) |>
  left_join(threatened_spp, by = "sci_name") |>
  dplyr::select(sci_name, iucn, range_area_km2, geom) |>
  st_make_valid()

cat(sprintf("  Range features loaded: %d\n", nrow(ranges_sf)))

missing <- setdiff(threatened_names, unique(ranges_sf$sci_name))
if (length(missing) > 0) {
  cat(sprintf("  WARNING: %d threatened species not found in gpkg:\n", length(missing)))
  cat(paste(" ", missing, collapse = "\n"), "\n")
}

cat(sprintf("  Projecting to EPSG:%d...\n", EQUAL_AREA_CRS))
ranges_proj <- st_transform(ranges_sf, EQUAL_AREA_CRS)


# ─────────────────────────────────────────────────────────────────────────────
# STEP 3: DEFINE PA LAYERS
# Clean AOI files already have area_code assigned
# ─────────────────────────────────────────────────────────────────────────────
PA_LAYERS <- list(
  list(id = "pa",          path = PATHS$pa),
  list(id = "programs",    path = PATHS$programs),
  list(id = "potenciales", path = PATHS$potenc),
  list(id = "kba",         path = PATHS$kba),
  list(id = "wdpa",        path = PATHS$wdpa)
)


# ─────────────────────────────────────────────────────────────────────────────
# STEP 4: INTERSECTION FUNCTION
# ─────────────────────────────────────────────────────────────────────────────
compute_intersections_for_layer <- function(cfg, ranges_proj) {

  cat(sprintf("\n  Loading layer: %s\n", cfg$id))

  pa_sf <- st_read(cfg$path, quiet = TRUE) |>
    st_zm(drop = TRUE) |>
    st_make_valid() |>
    st_transform(EQUAL_AREA_CRS)

  if (!"area_code" %in% names(pa_sf)) {
    stop(sprintf(
      "area_code missing from layer '%s'. Use clean AOI files.", cfg$id
    ))
  }

  # Keep only area_code — everything else is in rsum_enriched
  pa_sf <- pa_sf |> dplyr::select(area_code)

  cat(sprintf("  PAs: %d\n", nrow(pa_sf)))

  cat("  Spatial index...\n")
  t0    <- proc.time()
  index <- st_intersects(ranges_proj, pa_sf)
  cat(sprintf("  Candidate pairs: %d\n", sum(lengths(index))))

  if (sum(lengths(index)) == 0) {
    cat("  No intersections found.\n")
    return(NULL)
  }

  cat("  Computing intersection areas...\n")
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
# STEP 6: COMBINE AND VALIDATE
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

cat(sprintf("  Records:        %d\n", nrow(all_inter)))
cat(sprintf("  Unique species: %d\n", n_distinct(all_inter$sci_name)))
cat(sprintf("  Unique areas:   %d\n", n_distinct(all_inter$area_code)))

# Validation: top 10 by range_fraction — should be narrow Andean endemics
cat("\n  Top 10 by range_fraction:\n")
all_inter |>
  arrange(desc(range_fraction)) |>
  dplyr::select(area_code, layer, sci_name, iucn,
                r_su_km2, R_s_km2, range_fraction) |>
  slice_head(n = 10) |>
  print()

cat(sprintf("\n  Saved: %s\n", master_out))
cat("\n══ COMPLETE ══\n")
cat("Next: run compute_metrics.R — CRI computed from these intersections\n")
