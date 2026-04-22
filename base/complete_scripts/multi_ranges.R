require(dplyr)
require(terra)

#______________________________________________________________________________
# GENERALIZED MULTI-LAYER SPECIES RICHNESS INTERSECTION
#______________________________________________________________________________
# ranges    : SpatVector of species ranges (must have sci_name column)
# spp_name  : character vector of species names (same order as ranges)
# layers    : named list of SpatVectors e.g.:
#             list(country = countries_sv,

#                  pa      = pa_sv,
#                  mosaic  = mosaics_sv,
#                  supermosaic = supermosaics_sv)
# id_fields : named list of column names to use as polygon ID per layer e.g.:
#             list(country = "country", pa = "nombre_1", mosaic = "nombre")
#             If NULL, a sequential ca_id is created automatically
#______________________________________________________________________________

RANGES_MULTI <- function(ranges, spp_name, layers, id_fields = NULL) {
  
  if (!"sci_name" %in% names(ranges)) ranges$sci_name <- spp_name
  
  # ── Slim ranges ONCE — only species attrs needed downstream ──────────────
  ranges_df <- as.data.frame(ranges)
  ranges_df$range_idx <- seq_len(nrow(ranges_df))
  keep_range_cols <- intersect(c("range_idx", "sci_name", "presence", "origin", "seasonal"),
                               names(ranges_df))
  ranges_slim <- ranges_df[, keep_range_cols, drop = FALSE]
  
  results <- lapply(names(layers), function(layer_name) {
    
    message("Processing layer: ", layer_name)
    lyr    <- layers[[layer_name]]
    lyr_df <- as.data.frame(lyr)
    
    id_col <- id_fields[[layer_name]]
    if (is.null(id_col) || !id_col %in% names(lyr_df)) {
      lyr_df$ca_id <- seq_len(nrow(lyr_df))
      lyr$ca_id    <- lyr_df$ca_id
      id_col       <- "ca_id"
    }
    
    # ── Intersection ──────────────────────────────────────────────────────────
    idx <- which(relate(ranges, lyr, relation = "intersects"), arr.ind = TRUE)
    
    if (nrow(idx) == 0) {
      message("  No intersections found for layer: ", layer_name)
      return(list(richness = NULL, spp_pa_df = NULL, aoi_ranges = NULL))
    }
    
    # ── Long table — slim ranges only, drop index cols immediately ────────────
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
    
    # ── Slim polygon table — id + area + pais only, deduplicated ─────────────
    name_candidates <- c("Nombre_1", "Nombre", "nombre_1", "nombre",
                         "NAME", "name", "NatName", "nat_name",
                         "COUNTRY", "country")
    name_col <- intersect(name_candidates, names(lyr_df))
    name_col <- if (length(name_col) > 0) name_col[1] else NULL
    
    area_cols <- intersect(c(id_col, name_col, "area_sqkm", "area_ha", "pais", "country"),
                           names(lyr_df))
    
    lyr_slim  <- lyr_df[, area_cols, drop = FALSE] |>
      dplyr::distinct(across(all_of(id_col)), .keep_all = TRUE)
    
    # Standardize the polygon name column
    if (!is.null(name_col) && name_col %in% names(lyr_slim) && name_col != "poly_name") {
      data.table::setnames(lyr_slim, name_col, "poly_name", skip_absent = TRUE)
    }
    
    # Normalize country column → pais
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
    
    # ── Richness per area ─────────────────────────────────────────────────────
    richness_df <- richness_df |>
      mutate(
        richness_per_km2   = if_else(!is.na(area_sqkm) & area_sqkm > 0,
                                     round(richness / area_sqkm, 4), NA_real_),
        richness_per_100ha = if_else(!is.na(area_ha)   & area_ha   > 0,
                                     round(richness / (area_ha / 100), 4), NA_real_)
      )
    
    # ── SAR residuals ─────────────────────────────────────────────────────────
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
    
    # ── spp_pa_df — thin, no many-to-many ────────────────────────────────────
    # Build list of columns to keep — include poly_name if it exists
    lookup_cols <- c("poly_id", "pais", "poly_name", "richness", "spp_list",
                     "richness_per_km2", "richness_per_100ha",
                     "richness_expected", "biodiv_surplus",
                     "biodiv_surplus_std", "richness_pct_country")
    lookup_cols <- intersect(lookup_cols, names(richness_df |> rename(poly_id = !!id_col)))
    
    richness_lookup <- richness_df |>
      rename(poly_id = !!id_col) |>
      dplyr::distinct(poly_id, .keep_all = TRUE) |>
      dplyr::select(all_of(lookup_cols))
    
    spp_pa_df <- rel_df |>
      group_by(poly_id) |>
      mutate(richness_in_polygon = n_distinct(sci_name)) |>
      ungroup() |>
      left_join(richness_lookup, by = "poly_id", relationship = "many-to-one")
    
    # ── Spatial output ────────────────────────────────────────────────────────
    lyr_out <- merge(lyr, richness_df, by = id_col, all.x = TRUE)
    values(lyr_out)$richness[is.na(values(lyr_out)$richness)] <- 0
    lyr_out$layer <- layer_name
    
    aoi_ranges <- ranges[unique(idx[, 1])]
    
    message("  ", layer_name, ": ", n_distinct(rel_df$sci_name),
            " species across ", n_distinct(rel_df$poly_id), " polygons")
    
    list(richness = lyr_out, spp_pa_df = spp_pa_df, aoi_ranges = aoi_ranges)
  })
  
  names(results) <- names(layers)
  
  all_spp_pa  <- bind_rows(lapply(results, `[[`, "spp_pa_df"))
  
  summary_tbl <- all_spp_pa |>
    group_by(layer) |>
    summarise(n_polygons = n_distinct(poly_id), n_species = n_distinct(sci_name),
              .groups = "drop")
  
  message("\n── Summary ──────────────────────────────")
  print(summary_tbl)
  
  list(by_layer = results, all_spp_pa = all_spp_pa, summary = summary_tbl)
}


