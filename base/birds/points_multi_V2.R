require(dplyr)
require(terra)
require(data.table)

#______________________________________________________________________________
# GENERALIZED MULTI-LAYER SPECIES RICHNESS FROM POINT OCCURRENCES
#______________________________________________________________________________
# PURPOSE:
#   Extract species richness per polygon from point occurrence data.
#   Mirrors RANGES_MULTI architecture — same output structure.
#   No derived metrics computed here. Run compute_metrics.R after this.
#
# PREREQUISITES — every SpatVector in `layers` must have:
#   area_code  : unique identifier  e.g. "PA_0042"
#   norm_name  : normalised display name (ASCII, trimmed)
#   pais       : country name
#   area_sqkm  : polygon area in km²
#   area_ha    : polygon area in hectares
#
# INPUTS:
#   points     : SpatVector of occurrence points
#                must have: scientific_name (display), sci_name (join key)
#   layers     : named list of SpatVectors satisfying prerequisites above
#   extra_cols : character vector of additional point columns to carry through
#                e.g. c("category", "family") — optional
#
# OUTPUTS (list):
#   $by_layer        — per-layer list:
#                        $richness   SpatVector with richness column added
#                        $spp_pa_df  long table: one row per species x polygon
#   $all_spp_pa      — $spp_pa_df combined across all layers
#   $richness_summary — one row per polygon x layer: INPUT for compute_metrics.R
#                       columns: area_code, norm_name, layer, pais,
#                                richness, spp_list, area_sqkm, area_ha
#   $summary         — layer-level counts
#______________________________________________________________________________

POINTS_MULTI <- function(points, layers, extra_cols = NULL) {

  message("Preparing points data...")

  points_dt <- as.data.table(as.data.frame(points, geom = NULL))
  points_dt[, point_idx := .I]

  # Keep scientific_name (richness), sci_name (join key), and any extras
  keep_cols <- intersect(
    unique(c("point_idx", "scientific_name", "sci_name", extra_cols)),
    names(points_dt)
  )
  points_dt <- points_dt[, .SD, .SDcols = keep_cols]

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

    # ── CRS alignment ─────────────────────────────────────────────────────────
    if (!terra::same.crs(points, lyr)) lyr <- terra::project(lyr, terra::crs(points))

    # ── Context table — area attributes, one row per polygon ─────────────────
    context <- as.data.table(lyr_df) |>
      _[, .(area_code, norm_name, pais, area_sqkm, area_ha)] |>
      unique(by = "area_code")

    # ── Points within polygons ────────────────────────────────────────────────
    extr <- as.data.table(terra::extract(lyr, points))
    setnames(extr, 1, "point_idx")

    if (nrow(extr) == 0 || !"area_code" %in% names(extr) ||
        all(is.na(extr$area_code))) {
      message("  No intersections found for layer: ", layer_name)
      return(list(richness = NULL, spp_pa_df = NULL, aoi_points = NULL))
    }

    # ── Long table: one row per point x polygon ───────────────────────────────
    rel_dt <- extr[!is.na(area_code), .(point_idx, area_code)] |>
      merge(points_dt, by = "point_idx", all.x = TRUE) |>
      merge(context,   by = "area_code", all.x = TRUE)

    rel_dt[, point_idx := NULL]
    rel_dt[, layer := layer_name]
    setkey(rel_dt, area_code, scientific_name)
    rel_dt <- unique(rel_dt)

    # ── Richness per polygon ──────────────────────────────────────────────────
    richness_dt <- rel_dt[, .(
      richness = uniqueN(scientific_name),
      spp_list = paste(sort(unique(scientific_name)), collapse = "; ")
    ), by = area_code]

    # ── spp_pa_df ─────────────────────────────────────────────────────────────
    richness_lookup <- richness_dt |>
      merge(context[, .(area_code, norm_name, pais)], by = "area_code") |>
      unique(by = "area_code")

    spp_pa_df <- rel_dt[, richness_in_polygon := uniqueN(scientific_name),
                        by = area_code] |>
      merge(richness_lookup, by = "area_code", all.x = TRUE)

    # ── Spatial output: richness merged onto original SpatVector ─────────────
    lyr_out <- merge(lyr, as.data.frame(richness_dt), by = "area_code", all.x = TRUE)
    terra::values(lyr_out)$richness[is.na(terra::values(lyr_out)$richness)] <- 0
    lyr_out$layer <- layer_name

    # Points that fell inside any polygon in this layer
    aoi_points <- points[unique(extr[!is.na(area_code), point_idx])]

    message("  ", layer_name, ": ", uniqueN(rel_dt$scientific_name),
            " species across ", uniqueN(rel_dt$area_code), " polygons")

    list(richness   = lyr_out,
         context    = context,
         spp_pa_df  = as.data.frame(spp_pa_df),
         aoi_points = aoi_points)
  })

  names(results) <- names(layers)

  # ── Combine across layers ─────────────────────────────────────────────────
  all_spp_pa <- rbindlist(lapply(results, `[[`, "spp_pa_df"), fill = TRUE)

  # ── richness_summary: INPUT for compute_metrics.R ────────────────────────
  richness_summary <- rbindlist(
    lapply(names(results), function(lyr_name) {
      lyr_out <- results[[lyr_name]]$richness
      ctx     <- results[[lyr_name]]$context
      if (is.null(lyr_out)) return(NULL)

      as.data.table(as.data.frame(lyr_out)) |>
        _[richness > 0, .(area_code, layer, richness, spp_list)] |>
        merge(ctx, by = "area_code")
    }),
    fill = TRUE
  ) |>
    _[, .(area_code, norm_name, layer, pais,
          richness, spp_list, area_sqkm, area_ha)]

  # ── Summary ───────────────────────────────────────────────────────────────
  summary_tbl <- all_spp_pa[, .(
    n_polygons = uniqueN(area_code),
    n_species  = uniqueN(scientific_name)
  ), by = layer]

  message("\n── Summary ──────────────────────────────")
  print(summary_tbl)

  list(
    by_layer         = results,
    all_spp_pa       = as.data.frame(all_spp_pa),
    richness_summary = as.data.frame(richness_summary),
    summary          = as.data.frame(summary_tbl)
  )
}


#______________________________________________________________________________
# USAGE
#______________________________________________________________________________
#
# occ_results <- POINTS_MULTI(
#   points     = occurrence_points_sv,
#   layers     = list(
#     country  = AOI1,
#     pa       = AOI2,
#     programs = AOI3,
#     potenc   = AOI4,
#     wdpa     = AOI5,
#     kba      = AOI6
#   ),
#   extra_cols = NULL   # add column names here to carry through to spp_pa_df
# )
#
# occ_metrics <- compute_metrics(occ_results$richness_summary)
