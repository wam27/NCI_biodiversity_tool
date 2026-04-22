require(dplyr)
require(terra)

#______________________________________________________________________________
# GENERALIZED MULTI-LAYER SPECIES RICHNESS INTERSECTION
#______________________________________________________________________________
# ranges    : SpatVector of species ranges (must have sci_name column)
# spp_name  : character vector of species names (same order as ranges)
# layers    : named list of SpatVectors — each must have area_code pre-assigned
#             e.g. list(country = AOI1, pa = AOI2, wdpa = AOI5)
# id_fields : named list mapping layer name → polygon ID column
#             e.g. list(country = "area_code", pa = "area_code", wdpa = "area_code")
#             Required — no fallback. Assign area_code before calling this function.
#______________________________________________________________________________

RANGES_MULTI <- function(ranges, spp_name, layers, id_fields) {

  if (!"sci_name" %in% names(ranges)) ranges$sci_name <- spp_name

  # ── Slim ranges once — only species attributes needed downstream ──────────
  ranges_df <- as.data.frame(ranges)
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

    # ── Species richness per polygon ──────────────────────────────────────────
    richness_df <- rel_df |>
      group_by(poly_id) |>
      summarise(
        richness = n_distinct(sci_name),
        spp_list = paste(sort(unique(sci_name)), collapse = "; "),
        .groups  = "drop"
      ) |>
      rename(!!id_col := poly_id)

    # ── Polygon attributes needed for metrics: area + country ─────────────────
    # Original name columns (nombre_1, nombre, etc.) are already in lyr and
    # flow through to lyr_out via the merge below — no need to carry them here.
    lyr_slim <- lyr_df |>
      dplyr::select(any_of(c(id_col, "area_sqkm", "area_ha", "pais", "country"))) |>
      dplyr::distinct(across(all_of(id_col)), .keep_all = TRUE)

    # ── Normalize country column to pais ──────────────────────────────────────
    # Needed because layers use different column names (KBAs use "country")
    col_lower <- tolower(names(lyr_slim))
    if (!"pais" %in% names(lyr_slim)) {
      country_col <- names(lyr_slim)[col_lower %in% c("country", "pais", "país")]
      if (length(country_col) > 0) {
        lyr_slim$pais <- coalesce(!!!lapply(country_col, function(x) lyr_slim[[x]]))
        lyr_slim[, setdiff(country_col, "pais")] <- NULL
      } else {
        lyr_slim$pais <- NA_character_
        message("  Warning: no country column found in layer: ", layer_name)
      }
    }

    richness_df <- left_join(richness_df, lyr_slim, by = id_col)

    # ── Richness density metrics ──────────────────────────────────────────────
    richness_df <- richness_df |>
      mutate(
        richness_per_km2   = if_else(!is.na(area_sqkm) & area_sqkm > 0,
                                     round(richness / area_sqkm, 4), NA_real_),
        richness_per_100ha = if_else(!is.na(area_ha) & area_ha > 0,
                                     round(richness / (area_ha / 100), 4), NA_real_)
      )

    # ── SAR residuals (biodiversity surplus) ─────────────────────────────────
    sar_data <- richness_df |>
      filter(!is.na(area_sqkm), area_sqkm > 0, richness > 0) |>
      mutate(log_area = log10(area_sqkm + 1), log_richness = log10(richness + 1))

    if (nrow(sar_data) > 2) {
      sar_model  <- lm(log_richness ~ log_area, data = sar_data)
      log_area_v <- log10(richness_df$area_sqkm + 1)
      expected_v <- 10^predict(sar_model, newdata = data.frame(log_area = log_area_v))
      surplus_v  <- richness_df$richness - expected_v
      richness_df <- richness_df |>
        mutate(
          richness_expected  = expected_v,
          biodiv_surplus     = round(surplus_v, 2),
          biodiv_surplus_std = round((surplus_v - mean(surplus_v, na.rm = TRUE)) /
                                       sd(surplus_v, na.rm = TRUE), 3)
        )
    } else {
      richness_df <- mutate(richness_df,
                            richness_expected  = NA_real_,
                            biodiv_surplus     = NA_real_,
                            biodiv_surplus_std = NA_real_)
    }

    # ── Richness as % of country max ──────────────────────────────────────────
    if ("pais" %in% names(richness_df)) {
      richness_df <- richness_df |>
        group_by(pais) |>
        mutate(richness_pct_country = round(richness / max(richness, na.rm = TRUE) * 100, 1)) |>
        ungroup()
    } else {
      richness_df <- mutate(richness_df, richness_pct_country = NA_real_)
    }

    # ── spp_pa_df: species x polygon long table with area-level metrics ───────
    lookup_cols <- intersect(
      c("poly_id", "pais", "richness", "spp_list",
        "richness_per_km2", "richness_per_100ha",
        "richness_expected", "biodiv_surplus",
        "biodiv_surplus_std", "richness_pct_country"),
      names(richness_df |> rename(poly_id = !!id_col))
    )

    richness_lookup <- richness_df |>
      rename(poly_id = !!id_col) |>
      dplyr::distinct(poly_id, .keep_all = TRUE) |>
      dplyr::select(all_of(lookup_cols))

    spp_pa_df <- rel_df |>
      group_by(poly_id) |>
      mutate(richness_in_polygon = n_distinct(sci_name)) |>
      ungroup() |>
      left_join(richness_lookup, by = "poly_id", relationship = "many-to-one")

    # ── Spatial output: merge richness metrics onto original SpatVector ───────
    lyr_out <- merge(lyr, richness_df, by = id_col, all.x = TRUE)
    values(lyr_out)$richness[is.na(values(lyr_out)$richness)] <- 0
    lyr_out$layer <- layer_name

    aoi_ranges <- ranges[unique(idx[, 1])]

    message("  ", layer_name, ": ", n_distinct(rel_df$sci_name),
            " species across ", n_distinct(rel_df$poly_id), " polygons")

    list(richness = lyr_out, spp_pa_df = spp_pa_df, aoi_ranges = aoi_ranges)
  })

  names(results) <- names(layers)

  all_spp_pa <- bind_rows(lapply(results, `[[`, "spp_pa_df"))

  summary_tbl <- all_spp_pa |>
    group_by(layer) |>
    summarise(
      n_polygons = n_distinct(poly_id),
      n_species  = n_distinct(sci_name),
      .groups    = "drop"
    )

  message("\n── Summary ──────────────────────────────")
  print(summary_tbl)

  list(by_layer = results, all_spp_pa = all_spp_pa, summary = summary_tbl)
}
