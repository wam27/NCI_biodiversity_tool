library(sf)
library(dplyr)
library(data.table)
library(tidyr)

sf::sf_use_s2(FALSE)

#______________________________________________________________________________
# COMPUTE SPECIES RANGE INTERSECTION AREAS FOR CRI
#
# v5 FIX (affects BIRDS as well as mammals): STEP 4 no longer globs the output
# directory. It builds the file list from names(layers), so stray CSVs left by
# other taxa or earlier runs can never be merged in. Any such files are
# reported and ignored. This supersedes the v4 fix, which only excluded the
# master file and still let other strays through.
# REMINDER: out_dir and resume ALREADY EXIST. For a non-bird taxon call:
#   compute_intersections(rsum_enriched, ranges, layers,
#     out_dir = "Data/Ranges/MAMMALS_IUCN/output_ranges/intersections",
#     resume  = FALSE)
#______________________________________________________________________________
# PURPOSE:
#   For each threatened species × each protected area, compute the intersection
#   area (r_su in km²) needed for the true Rodrigues et al. (2014) CRI formula.
#
# PREREQUISITE:
#   rsum_enriched must exist in the environment.
#   PA layers must be pre-loaded as terra SpatVectors with area_code assigned.
#   Species ranges must be pre-loaded and pre-filtered.
#
# INPUTS:
#   rsum_enriched  : enriched richness summary — provides threatened species
#                    list, IUCN categories, and global range sizes
#   ranges         : SpatVector of species ranges, already filtered to
#                    origin==1, presence==1, seasonal<=3
#   layers         : named list of SpatVectors (same structure as RANGES_MULTI)
#                    each must have area_code column
#   out_dir        : directory to write CSV outputs
#   resume         : if TRUE, skip layers whose output file already exists
#
# OUTPUT FILES (in out_dir):
#   intersections_[layer].csv      — one file per layer
#   intersections_all_layers.csv   — combined master file
#
# OUTPUT VALUE:
#   The combined intersections data frame (invisibly)
#______________________________________________________________________________

compute_intersections <- function(rsum_enriched,
                                  ranges,
                                  layers,
                                  out_dir = "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/intersections",
                                  resume  = TRUE) {

  EQUAL_AREA_CRS <- 6933
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

  # ── Validate inputs ─────────────────────────────────────────────────────────
  if (!exists("rsum_enriched") && missing(rsum_enriched))
    stop("rsum_enriched is required.")
  if (!inherits(ranges, "SpatVector"))
    stop("ranges must be a terra SpatVector.")
  if (!is.list(layers) || is.null(names(layers)))
    stop("layers must be a named list of SpatVectors.")
  for (nm in names(layers)) {
    if (!"area_code" %in% names(layers[[nm]]))
      stop(sprintf("Layer '%s' is missing area_code column.", nm))
  }

  # ══════════════════════════════════════════════════════════════════════════
  # STEP 1: EXTRACT THREATENED SPECIES FROM rsum_enriched
  # ══════════════════════════════════════════════════════════════════════════
  cat("STEP 1: Extracting threatened species from rsum_enriched\n")

  threatened_spp <- rsum_enriched |>
    dplyr::select(area_code, sci_names_list, category_list, range_km2_list) |>
    tidyr::unnest(cols = c(sci_names_list, category_list, range_km2_list)) |>
    rename(sci_name       = sci_names_list,
           iucn           = category_list,
           range_area_km2 = range_km2_list) |>
    filter(iucn %in% c("CR", "EN", "VU"),
           !is.na(sci_name),
           !is.na(range_area_km2),
           range_area_km2 > 0) |>
    distinct(sci_name, iucn, range_area_km2) |>
    group_by(sci_name, iucn) |>
    slice_max(range_area_km2, n = 1, with_ties = FALSE) |>
    ungroup()

  cat(sprintf("  Threatened species: %d  (CR:%d EN:%d VU:%d)\n",
              nrow(threatened_spp),
              sum(threatened_spp$iucn == "CR"),
              sum(threatened_spp$iucn == "EN"),
              sum(threatened_spp$iucn == "VU")))

  # ══════════════════════════════════════════════════════════════════════════
  # STEP 2: FILTER SPECIES RANGES TO THREATENED ONLY AND CONVERT TO SF
  # ══════════════════════════════════════════════════════════════════════════
  cat("\nSTEP 2: Preparing threatened species ranges\n")

  threatened_names <- unique(threatened_spp$sci_name)

  ranges_sf <- ranges |>
    # Filter to threatened species — terra subset
    (\(sv) sv[sv$sci_name %in% threatened_names, ])() |>
    st_as_sf() |>
    left_join(threatened_spp, by = "sci_name") |>
    dplyr::select(sci_name, iucn, range_area_km2) |>
    st_make_valid() |>
    st_transform(EQUAL_AREA_CRS)

  cat(sprintf("  Range features: %d\n", nrow(ranges_sf)))

  missing <- setdiff(threatened_names, unique(ranges_sf$sci_name))
  if (length(missing) > 0) {
    cat(sprintf("  WARNING: %d species not found in ranges SpatVector:\n",
                length(missing)))
    cat(paste(" ", missing, collapse = "\n"), "\n")
  }

  # ══════════════════════════════════════════════════════════════════════════
  # STEP 3: PROCESS EACH PA LAYER
  # ══════════════════════════════════════════════════════════════════════════
  cat("\nSTEP 3: Computing intersections per layer\n")

  for (layer_name in names(layers)) {

    out_file <- file.path(out_dir, paste0("intersections_", layer_name, ".csv"))

    if (resume && file.exists(out_file)) {
      cat(sprintf("\n  [SKIP] %s — output exists.\n", layer_name))
      next
    }

    cat(sprintf("\n══ %s ══\n", layer_name))
    t_layer <- proc.time()

    # Convert pre-loaded SpatVector to sf and project
    pa_sf <- layers[[layer_name]] |>
      st_as_sf() |>
      st_zm(drop = TRUE) |>
      st_make_valid() |>
      st_transform(EQUAL_AREA_CRS) |>
      dplyr::select(area_code)   # only what the loop needs

    cat(sprintf("  PAs: %d\n", nrow(pa_sf)))

    # Spatial index — bounding-box candidates
    cat("  Spatial index...\n")
    t0    <- proc.time()
    index <- st_intersects(ranges_sf, pa_sf)
    cat(sprintf("  Candidate pairs: %d\n", sum(lengths(index))))

    if (sum(lengths(index)) == 0) {
      cat("  No intersections found.\n")
      next
    }

    # Intersection loop
    cat("  Computing areas...\n")
    results <- vector("list", sum(lengths(index)))
    k <- 0L

    for (i in seq_len(nrow(ranges_sf))) {
      pa_indices <- index[[i]]
      if (length(pa_indices) == 0) next

      sp_geom <- ranges_sf[i, ]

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
          layer          = layer_name,
          sci_name       = sp_geom$sci_name,
          iucn           = sp_geom$iucn,
          r_su_km2       = r_su_km2,
          R_s_km2        = sp_geom$range_area_km2,
          range_fraction = pmin(r_su_km2 / sp_geom$range_area_km2, 1.0),
          stringsAsFactors = FALSE
        )
      }

      if (i %% 20 == 0 || i == nrow(ranges_sf)) {
        cat(sprintf("    %d / %d species  |  %d pairs  |  %ds\n",
                    i, nrow(ranges_sf), k,
                    round((proc.time() - t0)[["elapsed"]])))
      }
    }

    if (k == 0) {
      cat("  No valid intersections computed.\n")
      next
    }

    result_df <- bind_rows(results[seq_len(k)])
    fwrite(result_df, out_file)
    cat(sprintf("  Saved: %s  (%d rows, %.1f min)\n",
                out_file, nrow(result_df),
                round((proc.time() - t_layer)[["elapsed"]] / 60, 1)))
  }

  # ══════════════════════════════════════════════════════════════════════════
  # STEP 4: COMBINE ALL LAYERS
  # ══════════════════════════════════════════════════════════════════════════
  cat("\nSTEP 4: Combining all layers\n")

  # ── v5: DO NOT GLOB THE DIRECTORY ──────────────────────────────────────────
  # v3 globbed "^intersections_.*\\.csv$", which swept up ANY stray CSV whose
  # name happened to start with 'intersections_'. In practice that included
  # intersections_all_layers.csv itself (duplicating every record on a re-run)
  # AND, in one real case, a bird file that had been copied into the mammal
  # folder under the name intersections_mammals.csv — 53,188 bird records were
  # silently merged into a mammal run.
  # v4 only excluded the master, which fixed the symptom and not the cause.
  # v5 builds the list DETERMINISTICALLY from the layers that were requested,
  # so nothing else in the directory can ever be picked up.
  master_out <- file.path(out_dir, "intersections_all_layers.csv")
  all_files  <- file.path(out_dir, paste0("intersections_", names(layers), ".csv"))
  present    <- file.exists(all_files)

  if (any(!present))
    warning("No output file for layer(s): ",
            paste(names(layers)[!present], collapse = ", "))

  all_files <- all_files[present]

  stray <- setdiff(
    list.files(out_dir, pattern = "^intersections_.*\\.csv$", full.names = TRUE),
    c(all_files, master_out))
  if (length(stray))
    message("  Ignoring ", length(stray), " file(s) not belonging to this run: ",
            paste(basename(stray), collapse = ", "))

  if (length(all_files) == 0) {
    warning("No intersection files found in: ", out_dir)
    return(invisible(NULL))
  }

  all_inter <- lapply(all_files, fread) |>
    bind_rows() |>
    mutate(range_fraction = pmin(pmax(range_fraction, 0), 1))

  fwrite(all_inter, master_out)

  cat(sprintf("  Records:        %d\n", nrow(all_inter)))
  cat(sprintf("  Unique species: %d\n", n_distinct(all_inter$sci_name)))
  cat(sprintf("  Unique areas:   %d\n", n_distinct(all_inter$area_code)))
  cat(sprintf("  Saved: %s\n",          master_out))
  cat("\n══ COMPLETE ══\n")

  invisible(all_inter)
}


#______________________________________________________________________________
# USAGE
#______________________________________________________________________________
#
# compute_intersections(
#   rsum_enriched = rsum_enriched,
#   ranges        = ranges_n,
#   layers        = list(
#     pa          = AOI2,
#     programs    = AOI3,
#     potenciales = AOI4,
#     wdpa        = AOI5,
#     kba         = AOI6
#   ),
#   out_dir = "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/intersections",
#   resume  = TRUE    # set FALSE to recompute everything from scratch
# )
