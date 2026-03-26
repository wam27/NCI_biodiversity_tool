POINTS_MULTI <- function(points, layers, id_fields = NULL, extra_cols = NULL) {
  
  # ── Convert points to data.frame ONCE outside the loop ────────────────────
  message("Preparing points data...")
  points_df <- as.data.frame(points, geom = NULL)
  points_df$point_idx <- seq_len(nrow(points_df))
  
  # Keep only requested columns + mandatory ones
  if (!is.null(extra_cols)) {
    keep      <- unique(c("point_idx", "scientific_name", "sci_name", extra_cols))
    keep      <- keep[keep %in% names(points_df)]
    points_df <- points_df[, keep, drop = FALSE]
  }
  
  # Convert to data.table for faster joins
  data.table::setDT(points_df)
  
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
    
    # ── Convert lyr to data.frame ONCE per layer ───────────────────────────── 
    lyr_df_full <- as.data.frame(lyr)
    
    # ── Points within polygons ─────────────────────────────────────────────────
    extr <- terra::extract(lyr, points)
    data.table::setDT(extr)
    data.table::setnames(extr, 1, "point_idx")
    
    if (nrow(extr) == 0 || !id_col %in% names(extr) || all(is.na(extr[[id_col]]))) {
      message("  No intersections found for layer: ", layer_name)
      return(list(richness = NULL, spp_pa_df = NULL))
    }
    
    # Only keep point_idx and id_col from extract output
    extr <- extr[, .SD, .SDcols = c("point_idx", id_col)]
    extr <- extr[!is.na(extr[[id_col]])]
    
    rel_df <- merge(extr, points_df, by = "point_idx",
                    allow.cartesian = TRUE)
    rel_df[, poly_id := .SD[[id_col]], .SDcols = id_col]
    rel_df[, layer   := layer_name]
    
    # ── Species richness per polygon ───────────────────────────────────────────
    richness_dt <- rel_df[
      !is.na(poly_id),
      .(
        richness = data.table::uniqueN(scientific_name),
        spp_list = paste(sort(unique(scientific_name)), collapse = "; ")
      ),
      by = poly_id
    ]
    data.table::setnames(richness_dt, "poly_id", id_col)
    
    # ── Join area and country from spatial layer ───────────────────────────────
    area_cols <- intersect(c(id_col, "area_sqkm", "area_ha", "pais", "country"),
                           names(lyr_df_full))
    lyr_area <- data.table::as.data.table(lyr_df_full) |>
      _[, .SD, .SDcols = intersect(
        c(id_col, "area_sqkm", "area_ha", "pais", "country", "COUNTRY"),
        names(lyr_df_full)
      )]
    
    # Normalize pais/country
    if (!"pais" %in% names(lyr_area) && "country" %in% names(lyr_area)) {
      data.table::setnames(lyr_area, "country", "pais")
    }
    if ("country" %in% names(lyr_area)) lyr_area[, country := NULL]
    
    richness_dt <- merge(richness_dt, lyr_area, by = id_col, all.x = TRUE)
    
    # ── Richness per area ─────────────────────────────────────────────────────
    richness_dt[, richness_per_km2   := data.table::fifelse(
      !is.na(area_sqkm) & area_sqkm > 0, round(richness / area_sqkm, 4), NA_real_)]
    richness_dt[, richness_per_100ha := data.table::fifelse(
      !is.na(area_ha) & area_ha > 0, round(richness / (area_ha / 100), 4), NA_real_)]
    
    # ── Biodiversity surplus (SAR residuals) ──────────────────────────────────
    sar_data <- richness_dt[!is.na(area_sqkm) & area_sqkm > 0 & richness > 0]
    sar_data[, log_area     := log10(area_sqkm + 1)]
    sar_data[, log_richness := log10(richness  + 1)]
    
    if (nrow(sar_data) > 2) {
      sar_model <- lm(log_richness ~ log_area, data = sar_data)
      richness_dt[, log_area           := log10(area_sqkm + 1)]
      richness_dt[, richness_expected  := 10^predict(sar_model,
                    newdata = data.frame(log_area = log10(area_sqkm + 1)))]
      richness_dt[, biodiv_surplus     := round(richness - richness_expected, 2)]
      richness_dt[, biodiv_surplus_std := round(scale(richness - richness_expected)[,1], 3)]
      richness_dt[, log_area           := NULL]
    } else {
      richness_dt[, c("richness_expected",
                      "biodiv_surplus",
                      "biodiv_surplus_std") := NA_real_]
    }
    
    # ── Richness as % of country max ──────────────────────────────────────────
    if ("pais" %in% names(richness_dt)) {
      richness_dt[, richness_pct_country := round(
        richness / max(richness, na.rm = TRUE) * 100, 1), by = pais]
    } else {
      richness_dt[, richness_pct_country := NA_real_]
    }
    
    # ── Full species x polygon table ───────────────────────────────────────────
    rel_df[, richness_in_polygon := data.table::uniqueN(scientific_name), by = poly_id]
    
    richness_for_join <- data.table::copy(richness_dt)
    data.table::setnames(richness_for_join, id_col, "poly_id")
    
    spp_pa_df <- merge(rel_df, richness_for_join,
                       by = "poly_id", suffixes = c("", "_agg"), all.x = TRUE, allow.cartesian = TRUE)
    
    # ── Spatial polygons with richness joined back ─────────────────────────────
    lyr_out       <- merge(lyr, as.data.frame(richness_dt), by = id_col, all.x = TRUE)
    terra::values(lyr_out)$richness[is.na(terra::values(lyr_out)$richness)] <- 0
    lyr_out$layer <- layer_name
    
    message("  ", layer_name, ": ", data.table::uniqueN(rel_df$scientific_name),
            " species across ", data.table::uniqueN(rel_df$poly_id), " polygons")
    
    list(richness = lyr_out, spp_pa_df = as.data.frame(spp_pa_df))
  })
  
  names(results) <- names(layers)
  
  # ── Combined long table across all layers ──────────────────────────────────
  all_spp_pa <- data.table::rbindlist(
    lapply(results, `[[`, "spp_pa_df"), fill = TRUE)
  
  # ── Summary ────────────────────────────────────────────────────────────────
  summary_tbl <- all_spp_pa[, .(
    n_polygons = data.table::uniqueN(poly_id),
    n_species  = data.table::uniqueN(scientific_name)
  ), by = layer]
  
  message("\n── Summary ──────────────────────────────")
  print(summary_tbl)
  
  return(list(
    by_layer   = results,
    all_spp_pa = as.data.frame(all_spp_pa),
    summary    = as.data.frame(summary_tbl)
  ))
}
