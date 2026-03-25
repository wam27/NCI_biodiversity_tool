POINTS_MULTI <- function(points, layers, id_fields = NULL, extra_cols = NULL) {
  
  points_df <- as.data.frame(points)
  points_df$point_idx <- seq_len(nrow(points_df))
  
  # Keep only requested columns + mandatory ones
  if (!is.null(extra_cols)) {
    keep      <- unique(c("point_idx", "scientific_name", "sci_name", extra_cols))
    keep      <- keep[keep %in% names(points_df)]
    points_df <- points_df[, keep]
  }
  
  results <- lapply(names(layers), function(layer_name) {
    
    message("Processing layer: ", layer_name)
    lyr    <- layers[[layer_name]]
    id_col <- if (!is.null(id_fields[[layer_name]])) id_fields[[layer_name]] else NULL
    
    if (is.null(id_col) || !id_col %in% names(lyr)) {
      lyr$ca_id <- seq_len(nrow(lyr))
      id_col    <- "ca_id"
    }
    
    # ── CRS alignment ─────────────────────────────────────────────────────────
    if (!terra::same.crs(points, lyr)) {
      lyr <- terra::project(lyr, terra::crs(points))
    }
    
    # ── Points within polygons ─────────────────────────────────────────────────
    extr <- terra::extract(lyr, points) |> as.data.frame()
    names(extr)[1] <- "point_idx"
    
    if (nrow(extr) == 0 || !id_col %in% names(extr) || all(is.na(extr[[id_col]]))) {
      message("  No intersections found for layer: ", layer_name)
      return(list(richness = NULL, spp_pa_df = NULL))
    }
    
    # ── Join point attributes ──────────────────────────────────────────────────
    rel_df <- extr |>
      dplyr::filter(!is.na(.data[[id_col]])) |>
      dplyr::left_join(points_df, by = "point_idx", suffix = c("_poly", "_spp")) |>
      dplyr::mutate(
        poly_id = .data[[id_col]],
        layer   = layer_name
      )
    
    # ── Species richness per polygon ───────────────────────────────────────────
    richness_df <- rel_df |>
      dplyr::group_by(poly_id) |>
      dplyr::summarise(
        richness = dplyr::n_distinct(scientific_name),
        spp_list = paste(sort(unique(scientific_name)), collapse = "; "),
        .groups  = "drop"
      ) |>
      dplyr::filter(!is.na(poly_id)) |>
      dplyr::rename(!!id_col := poly_id)
    
    # ── Join area and country from spatial layer ───────────────────────────────
    lyr_df <- as.data.frame(lyr) |>
      dplyr::select(
        dplyr::all_of(id_col),
        dplyr::any_of(c("area_sqkm", "area_ha", "pais", "country"))
      ) |>
      dplyr::mutate(
        pais = dplyr::coalesce(
          if ("pais"    %in% names(as.data.frame(lyr))) as.data.frame(lyr)$pais    else NA_character_,
          if ("country" %in% names(as.data.frame(lyr))) as.data.frame(lyr)$country else NA_character_
        )
      ) |>
      dplyr::select(-dplyr::any_of("country"))
    
    richness_df <- richness_df |>
      dplyr::left_join(lyr_df, by = id_col)
    
    # ── Richness per area ─────────────────────────────────────────────────────
    richness_df <- richness_df |>
      dplyr::mutate(
        richness_per_km2   = dplyr::if_else(
          !is.na(area_sqkm) & area_sqkm > 0,
          round(richness / area_sqkm, 4),
          NA_real_
        ),
        richness_per_100ha = dplyr::if_else(
          !is.na(area_ha) & area_ha > 0,
          round(richness / (area_ha / 100), 4),
          NA_real_
        )
      )
    
    # ── Biodiversity surplus (species-area relationship residuals) ────────────
    sar_data <- richness_df |>
      dplyr::filter(!is.na(area_sqkm), area_sqkm > 0, richness > 0) |>
      dplyr::mutate(
        log_area     = log10(area_sqkm + 1),
        log_richness = log10(richness  + 1)
      )
    
    if (nrow(sar_data) > 2) {
      sar_model <- lm(log_richness ~ log_area, data = sar_data)
      
      richness_df <- richness_df |>
        dplyr::mutate(
          log_area           = log10(area_sqkm + 1),
          richness_expected  = 10^predict(sar_model, newdata = data.frame(log_area = log10(area_sqkm + 1))),
          biodiv_surplus     = round(richness - richness_expected, 2),
          biodiv_surplus_std = round(scale(richness - richness_expected)[, 1], 3)
        ) |>
        dplyr::select(-log_area)
    } else {
      richness_df <- richness_df |>
        dplyr::mutate(
          richness_expected  = NA_real_,
          biodiv_surplus     = NA_real_,
          biodiv_surplus_std = NA_real_
        )
    }
    
    # ── Richness as % of country max ──────────────────────────────────────────
    if ("pais" %in% names(richness_df)) {
      richness_df <- richness_df |>
        dplyr::group_by(pais) |>
        dplyr::mutate(
          richness_pct_country = round(richness / max(richness, na.rm = TRUE) * 100, 1)
        ) |>
        dplyr::ungroup()
    } else {
      richness_df <- richness_df |>
        dplyr::mutate(richness_pct_country = NA_real_)
    }
    
    
    # ── Full species x polygon table ───────────────────────────────────────────
    spp_pa_df <- rel_df |>
      dplyr::group_by(poly_id) |>
      dplyr::mutate(richness_in_polygon = dplyr::n_distinct(scientific_name)) |>
      dplyr::ungroup() |>
      # Join normalized richness metrics back in
      dplyr::left_join(
        richness_df |> dplyr::rename(poly_id = !!id_col),
        by = "poly_id",
        suffix = c("", "_agg")
      )
    
    # ── Spatial polygons with richness joined back ─────────────────────────────
    lyr_out       <- merge(lyr, richness_df, by = id_col, all.x = TRUE)
    terra::values(lyr_out)$richness[is.na(terra::values(lyr_out)$richness)] <- 0
    lyr_out$layer <- layer_name
    
    message("  ", layer_name, ": ", dplyr::n_distinct(rel_df$scientific_name),
            " species across ", dplyr::n_distinct(rel_df$poly_id), " polygons")
    
    list(richness = lyr_out, spp_pa_df = spp_pa_df)
  })
  
  names(results) <- names(layers)
  
  # ── Combined long table across all layers ──────────────────────────────────
  all_spp_pa <- dplyr::bind_rows(lapply(results, `[[`, "spp_pa_df"))
  
  # ── Summary ────────────────────────────────────────────────────────────────
  summary_tbl <- all_spp_pa |>
    dplyr::group_by(layer) |>
    dplyr::summarise(
      n_polygons = dplyr::n_distinct(poly_id),
      n_species  = dplyr::n_distinct(scientific_name),
      .groups    = "drop"
    )
  
  message("\n── Summary ──────────────────────────────")
  print(summary_tbl)
  
  return(list(
    by_layer   = results,
    all_spp_pa = all_spp_pa,
    summary    = summary_tbl
  ))
}