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
    
    # ── Full species x polygon table ───────────────────────────────────────────
    spp_pa_df <- rel_df |>
      dplyr::group_by(poly_id) |>
      dplyr::mutate(richness_in_polygon = dplyr::n_distinct(scientific_name)) |>
      dplyr::ungroup()
    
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