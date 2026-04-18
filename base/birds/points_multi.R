POINTS_MULTI <- function(points, layers, id_fields = NULL, extra_cols = NULL) {
  
  message("Preparing points data...")
  points_df <- data.table::as.data.table(as.data.frame(points, geom = NULL))
  points_df[, point_idx := .I]
  
  # ── Slim to only what's needed downstream ────────────────────────────────
  # scientific_name: richness; sci_name: join key for dashboard; 
  # extra_cols: any user-requested passthrough columns
  keep_cols <- intersect(
    unique(c("point_idx", "scientific_name", "sci_name", extra_cols)),
    names(points_df)
  )
  points_df <- points_df[, .SD, .SDcols = keep_cols]
  
  results <- lapply(names(layers), function(layer_name) {
    
    message("Processing layer: ", layer_name)
    lyr    <- layers[[layer_name]]
    lyr_df <- as.data.frame(lyr)
    
    id_col <- if (!is.null(id_fields[[layer_name]]) &&
                  id_fields[[layer_name]] %in% names(lyr_df))
      id_fields[[layer_name]] else {
        lyr$ca_id    <- seq_len(nrow(lyr_df))
        lyr_df$ca_id <- seq_len(nrow(lyr_df))
        "ca_id"
      }
    
    # ── CRS alignment ─────────────────────────────────────────────────────────
    if (!terra::same.crs(points, lyr)) lyr <- terra::project(lyr, terra::crs(points))
    
    # ── Slim polygon table — id + area + pais only, deduplicated ─────────────
    # Include the name column alongside area and country
    name_candidates <- c("Nombre_1", "Nombre", "nombre_1", "nombre",
                         "NAME", "name", "NatName", "nat_name",
                         "COUNTRY", "country")
    name_col <- intersect(name_candidates, names(lyr_df))
    name_col <- if (length(name_col) > 0) name_col[1] else NULL
    
    area_cols <- intersect(c(id_col, name_col, "area_sqkm", "area_ha", "pais", "country"),
                           names(lyr_df))
    lyr_slim  <- data.table::as.data.table(lyr_df[, area_cols, drop = FALSE])
    lyr_slim  <- unique(lyr_slim, by = id_col)
    
    # Standardize the polygon name column
    if (!is.null(name_col) && name_col %in% names(lyr_slim) && name_col != "poly_name") {
      data.table::setnames(lyr_slim, name_col, "poly_name", skip_absent = TRUE)
    }
    
    # Normalize country → pais (case-insensitive, handles COUNTRY/Pais/País)
    col_lower <- tolower(names(lyr_slim))
    if (!"pais" %in% names(lyr_slim)) {
      country_col <- names(lyr_slim)[col_lower %in% c("country", "pais", "país")]
      if (length(country_col) > 0) {
        lyr_slim[, pais := get(country_col[1])]
        lyr_slim[, (setdiff(country_col, "pais")) := NULL]
      } else {
        lyr_slim[, pais := NA_character_]
        message("  Warning: no country column found in layer: ", layer_name)
      }
    }
    
    # ── Points within polygons ────────────────────────────────────────────────
    extr <- data.table::as.data.table(terra::extract(lyr, points))
    data.table::setnames(extr, 1, "point_idx")
    
    if (nrow(extr) == 0 || !id_col %in% names(extr) || all(is.na(extr[[id_col]]))) {
      message("  No intersections found for layer: ", layer_name)
      return(list(richness = NULL, spp_pa_df = NULL))
    }
    
    # ── Long table: ALL point cols + poly_id + pais ───────────────────────────
    extr   <- extr[!is.na(extr[[id_col]]),
                   .(point_idx, poly_id = .SD[[id_col]]), .SDcols = id_col]
    rel_dt <- merge(extr, points_df, by = "point_idx", all.x = TRUE)
    rel_dt <- merge(rel_dt, lyr_slim, by.x = "poly_id", by.y = id_col, all.x = TRUE)
    rel_dt[, point_idx := NULL]
    data.table::setkey(rel_dt, poly_id, scientific_name)
    rel_dt <- unique(rel_dt)
    
    # ── Species richness per polygon ──────────────────────────────────────────
    richness_dt <- rel_dt[, .(
      richness = data.table::uniqueN(scientific_name),
      spp_list = paste(sort(unique(scientific_name)), collapse = "; ")
    ), by = poly_id]
    
    richness_dt <- merge(richness_dt, lyr_slim,
                         by.x = "poly_id", by.y = id_col, all.x = TRUE)
    
    # ── Richness density ──────────────────────────────────────────────────────
    richness_dt[, richness_per_km2   := data.table::fifelse(
      !is.na(area_sqkm) & area_sqkm > 0, round(richness / area_sqkm, 4), NA_real_)]
    richness_dt[, richness_per_100ha := data.table::fifelse(
      !is.na(area_ha)   & area_ha   > 0, round(richness / (area_ha / 100), 4), NA_real_)]
    
    # ── SAR residuals ─────────────────────────────────────────────────────────
    sar_data <- richness_dt[!is.na(area_sqkm) & area_sqkm > 0 & richness > 0]
    if (nrow(sar_data) > 2) {
      sar_data[, log_area     := log10(area_sqkm + 1)]
      sar_data[, log_richness := log10(richness  + 1)]
      sar_model  <- lm(log_richness ~ log_area, data = sar_data)
      log_area_v <- log10(richness_dt$area_sqkm + 1)
      expected_v <- 10^predict(sar_model, newdata = data.frame(log_area = log_area_v))
      surplus_v  <- richness_dt$richness - expected_v
      richness_dt[, richness_expected  := expected_v]
      richness_dt[, biodiv_surplus     := round(surplus_v, 2)]
      richness_dt[, biodiv_surplus_std := round(
        (surplus_v - mean(surplus_v, na.rm = TRUE)) / sd(surplus_v, na.rm = TRUE), 3)]
    } else {
      richness_dt[, c("richness_expected", "biodiv_surplus",
                      "biodiv_surplus_std") := NA_real_]
    }
    
    # ── Richness as % of country max ──────────────────────────────────────────
    if ("pais" %in% names(richness_dt)) {
      richness_dt[, richness_pct_country := round(
        richness / max(richness, na.rm = TRUE) * 100, 1), by = pais]
    } else {
      richness_dt[, richness_pct_country := NA_real_]
    }
    
    # ── spp_pa_df — all point cols + pais (from rel_dt) + richness metrics ────
    richness_lookup <- unique(richness_dt[, .(
      poly_id, richness, spp_list,
      richness_per_km2, richness_per_100ha,
      richness_expected, biodiv_surplus,
      biodiv_surplus_std, richness_pct_country
    )], by = "poly_id")
    
    spp_pa_df <- rel_dt[, layer := layer_name]
    spp_pa_df[, richness_in_polygon := data.table::uniqueN(scientific_name), by = poly_id]
    spp_pa_df <- merge(spp_pa_df, richness_lookup, by = "poly_id", all.x = TRUE)
    
    # ── Spatial output ────────────────────────────────────────────────────────
    richness_out <- data.table::copy(richness_dt)
    data.table::setnames(richness_out, "poly_id", id_col)
    lyr_out <- merge(lyr, as.data.frame(richness_out), by = id_col, all.x = TRUE)
    terra::values(lyr_out)$richness[is.na(terra::values(lyr_out)$richness)] <- 0
    lyr_out$layer <- layer_name
    
    message("  ", layer_name, ": ", data.table::uniqueN(rel_dt$scientific_name),
            " species across ", data.table::uniqueN(rel_dt$poly_id), " polygons")
    
    list(richness = lyr_out, spp_pa_df = as.data.frame(spp_pa_df))
  })
  
  names(results) <- names(layers)
  
  all_spp_pa  <- data.table::rbindlist(lapply(results, `[[`, "spp_pa_df"), fill = TRUE)
  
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