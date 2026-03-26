POINTS_MULTI <- function(points, layers, id_fields = NULL, extra_cols = NULL) {
  
  # ── Minimal points table: only what's needed ──────────────────────────────
  message("Preparing points data...")
  keep_cols <- unique(c("scientific_name", "sci_name", extra_cols))
  all_pt_cols <- names(as.data.frame(points, geom = NULL))
  keep_cols <- intersect(keep_cols, all_pt_cols)
  
  points_df <- data.table::as.data.table(as.data.frame(points, geom = NULL))
  points_df[, point_idx := .I]
  
  if (!is.null(extra_cols)) {
    keep_cols <- intersect(unique(c("point_idx", "scientific_name", "sci_name", extra_cols)),
                           names(points_df))
    points_df <- points_df[, .SD, .SDcols = keep_cols]
  }
  
  results <- lapply(names(layers), function(layer_name) {
    
    message("Processing layer: ", layer_name)
    lyr    <- layers[[layer_name]]
    id_col <- if (!is.null(id_fields[[layer_name]]) &&
                  id_fields[[layer_name]] %in% names(lyr))
      id_fields[[layer_name]] else "ca_id"
    
    if (id_col == "ca_id") lyr$ca_id <- seq_len(nrow(lyr))
    
    # ── CRS alignment ─────────────────────────────────────────────────────────
    if (!terra::same.crs(points, lyr)) lyr <- terra::project(lyr, terra::crs(points))
    
    # ── Only extract the columns you actually need from lyr ───────────────────
    area_cols <- intersect(c(id_col, "area_sqkm", "area_ha", "pais", "country"),
                           names(lyr))
    lyr_slim <- data.table::as.data.table(as.data.frame(lyr)[, area_cols, drop = FALSE])
    
    if ("country" %in% names(lyr_slim) && !"pais" %in% names(lyr_slim)) {
      data.table::setnames(lyr_slim, "country", "pais")
    } else if ("country" %in% names(lyr_slim)) {
      lyr_slim[, country := NULL]
    }
    lyr_slim <- unique(lyr_slim, by = id_col)  # prevent cartesian on duplicate IDs
    
    # ── Points within polygons ────────────────────────────────────────────────
    extr <- data.table::as.data.table(terra::extract(lyr, points))
    data.table::setnames(extr, 1, "point_idx")
    
    if (nrow(extr) == 0 || !id_col %in% names(extr) || all(is.na(extr[[id_col]]))) {
      message("  No intersections found for layer: ", layer_name)
      return(list(richness = NULL, spp_pa_df = NULL))
    }
    
    # ── Minimal long table: resolve poly_id directly, then join point attrs ───
    extr <- extr[!is.na(extr[[id_col]]), .(point_idx, poly_id = .SD[[id_col]]),
                 .SDcols = id_col]
    
    # BUG FIX 1: initialize rel_dt by joining extr with point attributes
    rel_dt <- merge(extr, points_df, by = "point_idx", all.x = TRUE)
    
    # ── Add area/country metadata to rel_dt ──────────────────────────────────
    rel_dt <- merge(rel_dt, lyr_slim, by.x = "poly_id", by.y = id_col, all.x = TRUE)
    rel_dt[, point_idx := NULL]
    data.table::setkey(rel_dt, poly_id, scientific_name)
    rel_dt <- unique(rel_dt)
    
    # ── Species richness per polygon ──────────────────────────────────────────
    richness_dt <- rel_dt[, .(
      richness = data.table::uniqueN(scientific_name),
      spp_list = paste(sort(unique(scientific_name)), collapse = "; ")
    ), by = poly_id]
    
    # Join area/country metadata
    richness_dt <- merge(richness_dt, lyr_slim,
                         by.x = "poly_id", by.y = id_col, all.x = TRUE)
    
    # ── Richness density ──────────────────────────────────────────────────────
    richness_dt[, richness_per_km2   := data.table::fifelse(
      !is.na(area_sqkm) & area_sqkm > 0, round(richness / area_sqkm, 4), NA_real_)]
    richness_dt[, richness_per_100ha := data.table::fifelse(
      !is.na(area_ha)   & area_ha   > 0, round(richness / (area_ha / 100), 4), NA_real_)]
    
    # ── SAR residuals (biodiversity surplus) ─────────────────────────────────
    sar_data <- richness_dt[!is.na(area_sqkm) & area_sqkm > 0 & richness > 0]
    if (nrow(sar_data) > 2) {
      sar_data[, log_area     := log10(area_sqkm + 1)]
      sar_data[, log_richness := log10(richness  + 1)]
      sar_model <- lm(log_richness ~ log_area, data = sar_data)
      richness_dt[, richness_expected  := 10^predict(
        sar_model, newdata = data.frame(log_area = log10(area_sqkm + 1)))]
      richness_dt[, biodiv_surplus     := round(richness - richness_expected, 2)]
      richness_dt[, biodiv_surplus_std := round(scale(richness - richness_expected)[, 1], 3)]
    } else {
      richness_dt[, c("richness_expected", "biodiv_surplus",
                      "biodiv_surplus_std") := NA_real_]
    }
    
    # ── Richness as % of country max ─────────────────────────────────────────
    if ("pais" %in% names(richness_dt)) {
      richness_dt[, richness_pct_country := round(
        richness / max(richness, na.rm = TRUE) * 100, 1), by = pais]
    } else {
      richness_dt[, richness_pct_country := NA_real_]
    }
    
    summary_cols <- intersect(
      c("poly_id", "richness", "biodiv_surplus", "richness_pct_country"),  # <-- pais removed
      names(richness_dt)
    )
    spp_pa_df <- rel_dt[, layer := layer_name]
    spp_pa_df <- merge(spp_pa_df,
                       unique(richness_dt[, .SD, .SDcols = summary_cols], by = "poly_id"),
                       by = "poly_id", all.x = TRUE)
    
    # ── Spatial polygons with richness joined back ────────────────────────────
    richness_out <- data.table::copy(richness_dt)
    data.table::setnames(richness_out, "poly_id", id_col)
    lyr_out       <- merge(lyr, as.data.frame(richness_out), by = id_col, all.x = TRUE)
    terra::values(lyr_out)$richness[is.na(terra::values(lyr_out)$richness)] <- 0
    lyr_out$layer <- layer_name
    
    message("  ", layer_name, ": ", data.table::uniqueN(rel_dt$scientific_name),
            " species across ", data.table::uniqueN(rel_dt$poly_id), " polygons")
    
    list(richness = lyr_out, spp_pa_df = as.data.frame(spp_pa_df))
  })
  
  names(results) <- names(layers)
  
  # ── Combined table — only needed columns ──────────────────────────────────
  all_spp_pa <- data.table::rbindlist(lapply(results, `[[`, "spp_pa_df"), fill = TRUE)
  
  summary_tbl <- all_spp_pa[, .(
    n_polygons = data.table::uniqueN(poly_id),
    n_species  = data.table::uniqueN(scientific_name)
  ), by = layer]
  
  message("\n── Summary ──────────────────────────────")
  print(summary_tbl)
  
  return(list(by_layer   = results,
              all_spp_pa = as.data.frame(all_spp_pa),
              summary    = as.data.frame(summary_tbl)))
}