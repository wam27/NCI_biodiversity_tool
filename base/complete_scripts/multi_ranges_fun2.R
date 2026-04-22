require(dplyr)
require(terra)

#______________________________________________________________________________
# GENERALIZED MULTI-LAYER SPECIES RICHNESS INTERSECTION
#______________________________________________________________________________
# PURPOSE:
#   Spatial intersection of species ranges against multiple PA layers.
#   Outputs species richness per polygon. No derived metrics computed here.
#   Run compute_metrics.R after this to calculate density, SAR residuals, etc.
#
# INPUTS:
#   ranges    : SpatVector of species ranges (must have sci_name column)
#   spp_name  : character vector of species names (same order as ranges)
#   layers    : named list of SpatVectors — each must have area_code pre-assigned
#   id_fields : named list mapping layer name -> polygon ID column
#               e.g. list(pa = "area_code", wdpa = "area_code")
#               Required. No fallback. Assign area_code before calling this.
#
# OUTPUTS (list):
#   $by_layer        — per-layer list of:
#                        $richness   SpatVector with richness column added
#                        $spp_pa_df  long table: one row per species x polygon
#                        $aoi_ranges species ranges that intersected this layer
#   $all_spp_pa      — $spp_pa_df combined across all layers
#   $richness_summary — one row per polygon x layer with richness + area + pais
#                       INPUT for compute_metrics.R
#   $summary         — layer-level counts of polygons and species
#______________________________________________________________________________

RANGES_MULTI <- function(ranges, spp_name, layers, id_fields) {

  if (!"sci_name" %in% names(ranges)) ranges$sci_name <- spp_name

  # ── Slim ranges once — only species attributes needed downstream ──────────
  ranges_df       <- as.data.frame(ranges)
  ranges_df$range_idx <- seq_len(nrow(ranges_df))
  keep_range_cols <- intersect(
    c("range_idx", "sci_name", "presence", "origin", "seasonal"),
    names(ranges_df)
  )
  ranges_slim <- ranges_df[, keep_range_cols, drop = FALSE]

  results <- lapply(names(layers), function(layer_name) {

    message("Processing layer: ", layer_name)
    lyr    <- layers[[layer_name]]
    lyr_df <- as.data.frame(lyr)

    # ── Validate id_col ───────────────────────────────────────────────────────
    id_col <- id_fields[[layer_name]]
    if (is.null(id_col) || !id_col %in% names(lyr_df)) {
      stop(sprintf(
        "Column '%s' not found in layer '%s'. Assign area_code before calling RANGES_MULTI.",
        id_col, layer_name
      ))
    }

    # ── Intersection ──────────────────────────────────────────────────────────
    idx <- which(relate(ranges, lyr, relation = "intersects"), arr.ind = TRUE)

    if (nrow(idx) == 0) {
      message("  No intersections found for layer: ", layer_name)
      return(list(richness = NULL, spp_pa_df = NULL, aoi_ranges = NULL))
    }

    # ── Long table: one row per species x polygon ─────────────────────────────
    rel_df <- data.frame(range_idx = idx[, 1], poly_idx = idx[, 2]) |>
      left_join(ranges_slim, by = "range_idx") |>
      mutate(
        poly_id = lyr_df[[id_col]][poly_idx],
        layer   = layer_name
      ) |>
      dplyr::select(-range_idx, -poly_idx)

    # ── Richness per polygon ──────────────────────────────────────────────────
    richness_df <- rel_df |>
      group_by(poly_id) |>
      summarise(
        richness = n_distinct(sci_name),
        spp_list = paste(sort(unique(sci_name)), collapse = "; "),
        .groups  = "drop"
      ) |>
      rename(!!id_col := poly_id)

    # ── Polygon context: area + country ──────────────────────────────────────
    # Kept here so compute_metrics.R has the inputs it needs.
    # Original name columns (nombre_1, etc.) flow through lyr_out via merge.
    lyr_slim <- lyr_df |>
      dplyr::select(any_of(c(id_col, "area_sqkm", "area_ha", "pais", "country"))) |>
      dplyr::distinct(across(all_of(id_col)), .keep_all = TRUE)

    # Normalise country column -> pais (layers differ: KBAs use "country")
    col_lower <- tolower(names(lyr_slim))
    if (!"pais" %in% names(lyr_slim)) {
      country_col <- names(lyr_slim)[col_lower %in% c("country", "país")]
      if (length(country_col) > 0) {
        lyr_slim$pais <- coalesce(!!!lapply(country_col, function(x) lyr_slim[[x]]))
        lyr_slim[, setdiff(country_col, "pais")] <- NULL
      } else {
        lyr_slim$pais <- NA_character_
        message("  Warning: no country column found in layer: ", layer_name)
      }
    }

    richness_df <- left_join(richness_df, lyr_slim, by = id_col)

    # ── spp_pa_df: long table joined to polygon-level richness ───────────────
    richness_lookup <- richness_df |>
      rename(poly_id = !!id_col) |>
      dplyr::distinct(poly_id, .keep_all = TRUE) |>
      dplyr::select(any_of(c("poly_id", "pais", "richness", "spp_list")))

    spp_pa_df <- rel_df |>
      group_by(poly_id) |>
      mutate(richness_in_polygon = n_distinct(sci_name)) |>
      ungroup() |>
      left_join(richness_lookup, by = "poly_id", relationship = "many-to-one")

    # ── Spatial output: richness merged onto original SpatVector ─────────────
    lyr_out <- merge(lyr, richness_df, by = id_col, all.x = TRUE)
    values(lyr_out)$richness[is.na(values(lyr_out)$richness)] <- 0
    lyr_out$layer <- layer_name

    aoi_ranges <- ranges[unique(idx[, 1])]

    message("  ", layer_name, ": ", n_distinct(rel_df$sci_name),
            " species across ", n_distinct(rel_df$poly_id), " polygons")

    list(richness = lyr_out, spp_pa_df = spp_pa_df, aoi_ranges = aoi_ranges)
  })

  names(results) <- names(layers)

  # ── Combine across layers ─────────────────────────────────────────────────
  all_spp_pa <- bind_rows(lapply(results, `[[`, "spp_pa_df"))

  # ── richness_summary: polygon-level table — INPUT for compute_metrics.R ───
  richness_summary <- bind_rows(
    lapply(names(results), function(lyr_name) {
      lyr_out <- results[[lyr_name]]$richness
      if (is.null(lyr_out)) return(NULL)
      as.data.frame(lyr_out) |>
        dplyr::select(any_of(c(
          id_fields[[lyr_name]],   # area_code
          "layer", "pais",
          "richness", "spp_list",
          "area_sqkm", "area_ha"
        ))) |>
        rename(poly_id = !!id_fields[[lyr_name]]) |>
        filter(richness > 0)
    })
  )

  summary_tbl <- all_spp_pa |>
    group_by(layer) |>
    summarise(
      n_polygons = n_distinct(poly_id),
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
