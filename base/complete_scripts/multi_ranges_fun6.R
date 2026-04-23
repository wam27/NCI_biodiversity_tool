require(dplyr)
require(terra)

#______________________________________________________________________________
# GENERALIZED MULTI-LAYER SPECIES RICHNESS INTERSECTION
#______________________________________________________________________________
# PURPOSE:
#   Spatial intersection of species ranges against multiple PA layers.
#   Outputs species richness per polygon. No derived metrics computed here.
#   Run compute_metrics.R after this.
#
# PREREQUISITES — every SpatVector in `layers` must have:
#   area_code  : unique identifier  e.g. "PA_0042"
#   norm_name  : normalised display name (ASCII, trimmed)
#   pais       : country name
#   area_sqkm  : polygon area in km²
#   area_ha    : polygon area in hectares
#
# INPUTS:
#   ranges   : SpatVector of species ranges (must have sci_name column)
#   spp_name : character vector of species names (same order as ranges)
#   layers   : named list of SpatVectors satisfying prerequisites above
#
# OUTPUTS (list):
#   $by_layer        — per-layer list:
#                        $richness   SpatVector with richness column added
#                        $spp_pa_df  long table: one row per species x polygon
#                        $aoi_ranges species ranges that intersected this layer
#   $all_spp_pa      — $spp_pa_df combined across all layers
#   $richness_summary — one row per polygon x layer: INPUT for compute_metrics.R
#                       columns: area_code, norm_name, layer, pais,
#                                richness, spp_list, area_sqkm, area_ha
#   $summary         — layer-level counts
#______________________________________________________________________________

RANGES_MULTI <- function(ranges, spp_name, layers) {

  if (!"sci_name" %in% names(ranges)) ranges$sci_name <- spp_name

  # ── Slim ranges once ──────────────────────────────────────────────────────
  ranges_df           <- as.data.frame(ranges)
  ranges_df$range_idx <- seq_len(nrow(ranges_df))
  keep_range_cols     <- intersect(
    c("range_idx", "sci_name", "presence", "origin", "seasonal"),
    names(ranges_df)
  )
  ranges_slim <- ranges_df[, keep_range_cols, drop = FALSE]

  results <- lapply(names(layers), function(layer_name) {

    message("Processing layer: ", layer_name)
    lyr    <- layers[[layer_name]]
    lyr_df <- as.data.frame(lyr)

    # ── Validate required columns ─────────────────────────────────────────────
    required <- c("area_code", "norm_name", "pais", "area_sqkm", "area_ha")
    missing  <- setdiff(required, names(lyr_df))
    if (length(missing) > 0) {
      stop(sprintf(
        "Layer '%s' is missing required columns: %s",
        layer_name, paste(missing, collapse = ", ")
      ))
    }

    # ── Context table — area attributes, one row per polygon ─────────────────
    # Kept separate from richness_df to avoid terra::merge column conflicts.
    context <- lyr_df |>
      dplyr::select(area_code, norm_name, pais, area_sqkm, area_ha) |>
      dplyr::distinct(area_code, .keep_all = TRUE)

    # ── Intersection ──────────────────────────────────────────────────────────
    idx <- which(relate(ranges, lyr, relation = "intersects"), arr.ind = TRUE)

    if (nrow(idx) == 0) {
      message("  No intersections found for layer: ", layer_name)
      return(list(richness = NULL, context = context,
                  spp_pa_df = NULL, aoi_ranges = NULL))
    }

    # ── Long table: one row per species x polygon ─────────────────────────────
    rel_df <- data.frame(range_idx = idx[, 1], poly_idx = idx[, 2]) |>
      left_join(ranges_slim, by = "range_idx") |>
      mutate(
        area_code = lyr_df$area_code[poly_idx],
        layer     = layer_name
      ) |>
      dplyr::select(-range_idx, -poly_idx)

    # ── Richness per polygon ──────────────────────────────────────────────────
    # Only area_code + richness + spp_list — no context columns here.
    # This prevents terra::merge from encountering duplicate column names.
    richness_df <- rel_df |>
      group_by(area_code) |>
      summarise(
        richness = n_distinct(sci_name),
        spp_list = paste(sort(unique(sci_name)), collapse = "; "),
        .groups  = "drop"
      )

    # ── spp_pa_df: long table with area-level context joined ─────────────────
    richness_lookup <- richness_df |>
      left_join(context |> dplyr::select(area_code, norm_name, pais),
                by = "area_code")

    spp_pa_df <- rel_df |>
      group_by(area_code) |>
      mutate(richness_in_polygon = n_distinct(sci_name)) |>
      ungroup() |>
      left_join(richness_lookup, by = "area_code", relationship = "many-to-one")

    # ── Spatial output ────────────────────────────────────────────────────────
    # richness_df has only area_code + richness + spp_list — no conflicts
    lyr_out <- merge(lyr, richness_df, by = "area_code", all.x = TRUE)
    values(lyr_out)$richness[is.na(values(lyr_out)$richness)] <- 0
    lyr_out$layer <- layer_name

    aoi_ranges <- ranges[unique(idx[, 1])]

    message("  ", layer_name, ": ", n_distinct(rel_df$sci_name),
            " species across ", n_distinct(rel_df$area_code), " polygons")

    list(richness   = lyr_out,
         context    = context,
         spp_pa_df  = spp_pa_df,
         aoi_ranges = aoi_ranges)
  })

  names(results) <- names(layers)

  # ── Combine spp_pa across layers ──────────────────────────────────────────
  all_spp_pa <- bind_rows(lapply(results, `[[`, "spp_pa_df"))

  # ── richness_summary: built from richness + context, bypassing terra ──────
  richness_summary <- bind_rows(
    lapply(names(results), function(lyr_name) {
      lyr_out <- results[[lyr_name]]$richness
      ctx     <- results[[lyr_name]]$context
      if (is.null(lyr_out)) return(NULL)

      as.data.frame(lyr_out) |>
        dplyr::select(area_code, layer, richness, spp_list) |>
        filter(richness > 0) |>
        left_join(ctx, by = "area_code")
    })
  ) |>
  dplyr::select(area_code, norm_name, layer, pais,
                richness, spp_list, area_sqkm, area_ha)

  # ── Summary ───────────────────────────────────────────────────────────────
  summary_tbl <- all_spp_pa |>
    group_by(layer) |>
    summarise(
      n_polygons = n_distinct(area_code),
      n_species  = n_distinct(sci_name),
      .groups    = "drop"
    )

  message("\n── Summary ──────────────────────────────")
  print(summary_tbl)

  list(
    by_layer         = results,
    all_spp_pa       = all_spp_pa,
    richness_summary = richness_summary,
    summary          = summary_tbl
  )
}


#______________________________________________________________________________
# USAGE
#______________________________________________________________________________
#
# results <- RANGES_MULTI(
#   ranges   = bird_ranges_sv,
#   spp_name = bird_spp_names,
#   layers   = list(
#     country  = AOI1,
#     pa       = AOI2,
#     programs = AOI3,
#     potenc   = AOI4,
#     wdpa     = AOI5,
#     kba      = AOI6
#   )
# )
#
# metrics <- compute_metrics(results$richness_summary)
