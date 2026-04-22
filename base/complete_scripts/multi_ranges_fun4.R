require(dplyr)
require(terra)
require(stringi)

#______________________________________________________________________________
# GENERALIZED MULTI-LAYER SPECIES RICHNESS INTERSECTION
#______________________________________________________________________________
# PURPOSE:
#   Spatial intersection of species ranges against multiple PA layers.
#   Outputs species richness per polygon. No derived metrics computed here.
#   Run compute_metrics.R after this to calculate density, SAR residuals, etc.
#
# PREREQUISITE:
#   Every SpatVector in `layers` must have an `area_code` column pre-assigned.
#   e.g.:  AOI2$area_code <- paste0("PA_", formatC(seq_len(nrow(AOI2)), width=4, flag="0"))
#
# INPUTS:
#   ranges      : SpatVector of species ranges (must have sci_name column)
#   spp_name    : character vector of species names (same order as ranges)
#   layers      : named list of SpatVectors with area_code pre-assigned
#   name_fields : named list mapping layer name -> display name column
#                 e.g. list(pa = "nombre_1", wdpa = "name", kba = "nat_name")
#                 The column is normalised (ASCII, trimmed) and stored as poly_name.
#                 If NULL for a layer, poly_name = area_code.
#
# OUTPUTS (list):
#   $by_layer        — per-layer list:
#                        $richness   SpatVector with richness column added
#                        $spp_pa_df  long table: one row per species x polygon
#                        $aoi_ranges species ranges that intersected this layer
#   $all_spp_pa      — $spp_pa_df combined across all layers
#   $richness_summary — one row per polygon x layer: INPUT for compute_metrics.R
#                       columns: area_code, poly_name, layer, pais,
#                                richness, spp_list, area_sqkm, area_ha
#   $summary         — layer-level counts
#______________________________________________________________________________

RANGES_MULTI <- function(ranges, spp_name, layers, name_fields = NULL) {

  if (!"sci_name" %in% names(ranges)) ranges$sci_name <- spp_name

  # ── Slim ranges once — only species attributes needed downstream ──────────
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

    # ── Normalise column names to lowercase — fixes capitalisation from shapefiles
    # (Area_sqkm -> area_sqkm, Nombre -> nombre, COUNTRY -> country, etc.)
    lyr_df        <- as.data.frame(lyr)
    names(lyr_df) <- tolower(names(lyr_df))

    # ── Validate area_code ────────────────────────────────────────────────────
    if (!"area_code" %in% names(lyr_df)) {
      stop(sprintf(
        "Column 'area_code' not found in layer '%s'. Assign it before calling RANGES_MULTI.",
        layer_name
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
        area_code = lyr_df$area_code[poly_idx],
        layer     = layer_name
      ) |>
      dplyr::select(-range_idx, -poly_idx)

    # ── Richness per polygon ──────────────────────────────────────────────────
    richness_df <- rel_df |>
      group_by(area_code) |>
      summarise(
        richness = n_distinct(sci_name),
        spp_list = paste(sort(unique(sci_name)), collapse = "; "),
        .groups  = "drop"
      )

    # ── Polygon context: name + area + country ────────────────────────────────
    lyr_slim <- lyr_df |>
      dplyr::select(any_of(c("area_code", "area_sqkm", "area_ha",
                              "pais", "country"))) |>
      dplyr::distinct(area_code, .keep_all = TRUE)

    # ── Add normalised display name as poly_name ──────────────────────────────
    name_col <- tolower(name_fields[[layer_name]])
    if (!is.null(name_col) && name_col %in% names(lyr_df)) {
      lyr_slim$poly_name <- stri_trans_general(
        as.character(lyr_df[[name_col]]), "Latin-ASCII"
      ) |> trimws()
    } else {
      lyr_slim$poly_name <- lyr_df$area_code   # safe fallback
      if (!is.null(name_fields[[layer_name]])) {
        message(sprintf(
          "  Warning: name column '%s' not found in layer '%s' — using area_code.",
          name_fields[[layer_name]], layer_name
        ))
      }
    }

    # ── Normalise country column -> pais ──────────────────────────────────────
    if (!"pais" %in% names(lyr_slim)) {
      country_col <- intersect(c("country", "país"), names(lyr_slim))
      if (length(country_col) > 0) {
        lyr_slim$pais <- coalesce(!!!lapply(country_col, function(x) lyr_slim[[x]]))
        lyr_slim[, setdiff(country_col, "pais")] <- NULL
      } else {
        lyr_slim$pais <- NA_character_
        message("  Warning: no country column found in layer: ", layer_name)
      }
    }

    richness_df <- left_join(richness_df, lyr_slim, by = "area_code")

    # ── spp_pa_df: long table joined to polygon-level richness ───────────────
    richness_lookup <- richness_df |>
      dplyr::distinct(area_code, .keep_all = TRUE) |>
      dplyr::select(any_of(c("area_code", "poly_name", "pais",
                              "richness", "spp_list")))

    spp_pa_df <- rel_df |>
      group_by(area_code) |>
      mutate(richness_in_polygon = n_distinct(sci_name)) |>
      ungroup() |>
      left_join(richness_lookup, by = "area_code", relationship = "many-to-one")

    # ── Spatial output: richness merged onto original SpatVector ─────────────
    lyr_out <- merge(lyr, richness_df, by = "area_code", all.x = TRUE)
    values(lyr_out)$richness[is.na(values(lyr_out)$richness)] <- 0
    lyr_out$layer <- layer_name

    aoi_ranges <- ranges[unique(idx[, 1])]

    message("  ", layer_name, ": ", n_distinct(rel_df$sci_name),
            " species across ", n_distinct(rel_df$area_code), " polygons")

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

      df        <- as.data.frame(lyr_out)
      names(df) <- tolower(names(df))   # normalise again after terra merge

      df |>
        dplyr::select(any_of(c(
          "area_code", "poly_name", "layer", "pais",
          "richness", "spp_list",
          "area_sqkm", "area_ha"
        ))) |>
        filter(richness > 0)
    })
  )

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
#   ranges      = bird_ranges_sv,
#   spp_name    = bird_spp_names,
#   layers      = list(
#     country  = AOI1,
#     pa       = AOI2,
#     programs = AOI3,
#     potenc   = AOI4,
#     wdpa     = AOI5,
#     kba      = AOI6
#   ),
#   name_fields = list(
#     country  = "country",
#     pa       = "nombre_1",
#     programs = "nombre",
#     potenc   = "nombre",
#     wdpa     = "name",
#     kba      = "nat_name"
#   )
# )
