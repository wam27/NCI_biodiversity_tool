require(dplyr)
require(terra)
require(data.table)

#______________________________________________________________________________
# HELPER: Standardize layer columns
#______________________________________________________________________________
# PURPOSE:
#   Make any SpatVector compatible with POINTS_MULTI by:
#     1. Mapping common column names to the required schema
#     2. Deriving missing columns when possible
#     3. Filling unavoidable gaps with safe defaults
#     4. Warning the user about what was auto-filled
#
# REQUIRED OUTPUT COLUMNS:
#   area_code, norm_name, pais, area_sqkm, area_ha
#
# ARGUMENTS:
#   lyr          : SpatVector
#   layer_name   : character — layer label (for messages)
#   default_pais : character — country name to assign when 'pais' is missing
#                  Use this when you KNOW all polygons in the layer belong
#                  to one country. Default: "Unknown"
#______________________________________________________________________________

standardize_layer <- function(lyr, layer_name, default_pais = "Unknown") {
  
  nms <- names(lyr)
  
  # ── 1. Column name mapping ─────────────────────────────────────────────────
  #    Maps common field names from shapefiles/GIS sources to our schema.
  #    Only renames if the TARGET name doesn't already exist.
  
  alias_map <- list(
    norm_name = c("Nombre", "nombre", "NAME", "Name", "name",
                  "nombre_1", "NOMBRE", "nom", "sitename", "site_name"),
    area_ha   = c("Area_ha", "area_ha", "AREA_HA", "areaha", "GIS_AREA",
                  "rep_area", "hectares", "ha"),
    area_sqkm = c("Area_sqkm", "area_km2", "AREA_KM2", "areakm2",
                  "area_km", "sqkm", "km2"),
    pais      = c("Pais", "PAIS", "country", "Country", "COUNTRY",
                  "iso3", "ISO3", "pais_nombre"),
    area_code = c("Area_code", "AREA_CODE", "ID", "id", "code",
                  "site_id", "wdpaid", "WDPAID", "cod_area")
  )
  
  for (target in names(alias_map)) {
    if (target %in% nms) next                        # already exists, skip
    match <- intersect(alias_map[[target]], nms)
    if (length(match) > 0) {
      names(lyr)[names(lyr) == match[1]] <- target   # rename first match
      message("    [", layer_name, "] Mapped '", match[1], "' -> '", target, "'")
    }
  }
  
  nms <- names(lyr)  # refresh after renames
  
  # ── 2. Derive missing columns ──────────────────────────────────────────────
  
  # norm_name — CRITICAL: if still missing, nothing useful can be built
  if (!"norm_name" %in% nms) {
    stop(sprintf(
      "Layer '%s': no name column found. Expected one of: %s",
      layer_name, paste(alias_map$norm_name, collapse = ", ")
    ))
  }
  
  # Normalize the name text (strip accents, trim whitespace)
  lyr$norm_name <- stringi::stri_trans_general(as.character(lyr$norm_name), "Latin-ASCII") |>
    trimws()
  
  # area_code — generate from norm_name if missing
  if (!"area_code" %in% nms) {
    lyr$area_code <- paste0(
      toupper(abbreviate(layer_name, 3)), "_",
      sprintf("%04d", seq_len(nrow(lyr)))
    )
    message("    [", layer_name, "] Generated area_code (e.g., '",
            lyr$area_code[1], "')")
  }
  
  # pais — use default if missing
  if (!"pais" %in% nms) {
    lyr$pais <- default_pais
    message("    [", layer_name, "] No 'pais' column found — set to '",
            default_pais, "'")
  }
  lyr$pais <- stringi::stri_trans_general(as.character(lyr$pais), "Latin-ASCII") |>
    trimws()
  
  # area_ha — compute from geometry if missing
  if (!"area_ha" %in% nms) {
    if ("area_sqkm" %in% names(lyr)) {
      lyr$area_ha <- as.numeric(lyr$area_sqkm) * 100
      message("    [", layer_name, "] Derived area_ha from area_sqkm")
    } else {
      # Compute from the geometry itself
      lyr_proj <- terra::project(lyr, "EPSG:6933")  # equal-area CRS
      lyr$area_ha <- round(terra::expanse(lyr_proj, unit = "ha"), 2)
      message("    [", layer_name, "] Computed area_ha from polygon geometry")
    }
  }
  lyr$area_ha <- as.numeric(lyr$area_ha)
  
  # area_sqkm — derive from area_ha if missing
  if (!"area_sqkm" %in% names(lyr)) {
    lyr$area_sqkm <- round(lyr$area_ha / 100, 4)
    message("    [", layer_name, "] Derived area_sqkm from area_ha")
  }
  lyr$area_sqkm <- as.numeric(lyr$area_sqkm)
  
  # ── 3. Final validation ────────────────────────────────────────────────────
  required <- c("area_code", "norm_name", "pais", "area_sqkm", "area_ha")
  still_missing <- setdiff(required, names(lyr))
  if (length(still_missing) > 0) {
    stop(sprintf(
      "Layer '%s' still missing after standardization: %s",
      layer_name, paste(still_missing, collapse = ", ")
    ))
  }
  
  message("    [", layer_name, "] ✓ Standardized — ",
          nrow(lyr), " polygons ready")
  lyr
}


#______________________________________________________________________________
# GENERALIZED MULTI-LAYER SPECIES RICHNESS FROM POINT OCCURRENCES
#______________________________________________________________________________
# PURPOSE:
#   Extract species richness per polygon from point occurrence data.
#   Mirrors RANGES_MULTI architecture — same output structure.
#   No derived metrics computed here. Run compute_metrics.R after this.
#
# PREREQUISITES — every SpatVector in `layers` should ideally have:
#   area_code  : unique identifier  e.g. "PA_0042"
#   norm_name  : normalised display name (ASCII, trimmed)
#   pais       : country name
#   area_sqkm  : polygon area in km²
#   area_ha    : polygon area in hectares
#
#   ** If columns are missing, standardize_layer() will attempt to
#      derive or fill them automatically. See alias_map for recognized
#      column names from common GIS sources. **
#
# INPUTS:
#   points       : SpatVector of occurrence points
#                  must have: scientific_name (display), sci_name (join key)
#   layers       : named list of SpatVectors
#   extra_cols   : character vector of additional point columns to carry through
#   default_pais : character — country to assign when pais column is missing
#                  Can also be a named list matching layer names:
#                  e.g. list(aoi1 = "Peru", aoi2 = "Ecuador")
#
# OUTPUTS (list):
#   $by_layer        — per-layer list:
#                        $richness   SpatVector with richness column added
#                        $spp_pa_df  long table: one row per species x polygon
#   $all_spp_pa      — $spp_pa_df combined across all layers
#   $richness_summary — one row per polygon x layer: INPUT for compute_metrics.R
#   $summary         — layer-level counts
#______________________________________________________________________________

POINTS_MULTI <- function(points, layers, extra_cols = NULL,
                         default_pais = "Unknown") {
  
  message("Preparing points data...")
  
  points_dt <- as.data.table(as.data.frame(points, geom = NULL))
  points_dt[, point_idx := .I]
  
  keep_cols <- intersect(
    unique(c("point_idx", "scientific_name", "sci_name", extra_cols)),
    names(points_dt)
  )
  points_dt <- points_dt[, .SD, .SDcols = keep_cols]
  
  results <- lapply(names(layers), function(layer_name) {
    
    message("Processing layer: ", layer_name)
    lyr <- layers[[layer_name]]
    
    # ── NEW: Standardize columns before anything else ─────────────────────
    #    Resolve the default_pais for this specific layer
    dp <- if (is.list(default_pais)) {
      default_pais[[layer_name]] %||% "Unknown"
    } else {
      default_pais
    }
    lyr <- standardize_layer(lyr, layer_name, default_pais = dp)
    # ─────────────────────────────────────────────────────────────────────
    
    lyr_df <- as.data.frame(lyr)
    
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
    
    # ── Spatial output ────────────────────────────────────────────────────────
    lyr_out <- merge(lyr, as.data.frame(richness_dt), by = "area_code", all.x = TRUE)
    terra::values(lyr_out)$richness[is.na(terra::values(lyr_out)$richness)] <- 0
    lyr_out$layer <- layer_name
    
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
  
  # ── richness_summary ──────────────────────────────────────────────────────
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