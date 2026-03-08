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
#             list(country = "NAME", pa = "NAME", mosaic = "ID", supermosaic = "ID")
#             If NULL, a sequential ca_id is created automatically
#______________________________________________________________________________

RANGES_MULTI <- function(ranges, spp_name, layers, id_fields = NULL) {
  
  # Attach species names to ranges if not already there
  if (!"sci_name" %in% names(ranges)) {
    ranges$sci_name <- spp_name
  }
  
  # Process each layer independently
  results <- lapply(names(layers), function(layer_name) {
    
    message("Processing layer: ", layer_name)
    lyr <- layers[[layer_name]]
    
    # Ensure unique polygon ID
    id_col <- if (!is.null(id_fields[[layer_name]])) id_fields[[layer_name]] else NULL
    
    if (is.null(id_col) || !id_col %in% names(lyr)) {
      lyr$ca_id <- seq_len(nrow(lyr))
      id_col    <- "ca_id"
    }
    
    # ── Intersection ──────────────────────────────────────────────────────────
    rel <- relate(ranges, lyr, relation = "intersects")
    idx <- which(rel, arr.ind = TRUE)
    
    if (nrow(idx) == 0) {
      message("  No intersections found for layer: ", layer_name)
      return(list(
        richness  = NULL,
        spp_pa_df = NULL,
        aoi_ranges = NULL
      ))
    }
    
    # ── Long table of species × polygon intersections ─────────────────────────
    rel_df <- data.frame(
      range_idx = idx[, 1],
      poly_idx  = idx[, 2]
    ) %>%
      mutate(
        sci_name = spp_name[range_idx],
        poly_id  = as.data.frame(lyr)[[id_col]][poly_idx]
      )
    
    # ── Species richness per polygon ──────────────────────────────────────────
    richness_df <- rel_df %>%
      group_by(poly_id) %>%
      summarise(
        richness  = n_distinct(sci_name),
        spp_list  = paste(sort(unique(sci_name)), collapse = "; "),
        .groups   = "drop"
      ) %>%
      rename(!!id_col := poly_id)    # restore original column name
    
    # ── Full species × polygon table with polygon attributes ──────────────────
    spp_pa_df <- rel_df %>%
      group_by(poly_id) %>%
      mutate(richness_in_polygon = n_distinct(sci_name)) %>%
      ungroup() %>%
      left_join(as.data.frame(lyr) %>% mutate(poly_id = as.data.frame(lyr)[[id_col]]),
                by = "poly_id", relationship = "many-to-many") %>%
      mutate(layer = layer_name)
    
    # ── Spatial polygons with richness joined back ─────────────────────────────
    lyr_df        <- as.data.frame(lyr)
    lyr_df$poly_id <- lyr_df[[id_col]]
    lyr_rich       <- left_join(lyr_df, 
                                richness_df %>% rename(poly_id = !!id_col),
                                by = "poly_id")
    lyr_rich$richness[is.na(lyr_rich$richness)] <- 0
    
    lyr_out        <- lyr
    lyr_out        <- merge(lyr_out, 
                            richness_df, 
                            by = id_col, 
                            all.x = TRUE)
    values(lyr_out)$richness[is.na(values(lyr_out)$richness)] <- 0
    lyr_out$layer  <- layer_name
    
    # ── Ranges that intersect this layer at all ────────────────────────────────
    hit_range_idx <- unique(idx[, 1])
    aoi_ranges    <- ranges[hit_range_idx]
    
    message("  ", layer_name, ": ", n_distinct(rel_df$sci_name),
            " species across ", n_distinct(rel_df$poly_id), " polygons")
    
    list(
      richness   = lyr_out,     # SpatVector with richness per polygon
      spp_pa_df  = spp_pa_df,   # long table: species x polygon
      aoi_ranges = aoi_ranges   # ranges touching this layer
    )
  })
  
  names(results) <- names(layers)
  
  # ── Combined long table across all layers ─────────────────────────────────
  all_spp_pa <- bind_rows(lapply(results, `[[`, "spp_pa_df"))
  
  # ── Summary table: richness per layer ─────────────────────────────────────
  summary_tbl <- all_spp_pa %>%
    group_by(layer) %>%
    summarise(
      n_polygons = n_distinct(poly_id),
      n_species  = n_distinct(sci_name),
      .groups    = "drop"
    )
  
  message("\n── Summary ──────────────────────────────")
  print(summary_tbl)
  
  return(list(
    by_layer   = results,       # per-layer results (richness SpatVector + tables)
    all_spp_pa = all_spp_pa,    # combined long table
    summary    = summary_tbl    # quick overview
  ))
}

#______________________________________________________________________________
# USAGE
#______________________________________________________________________________
AOI1 <- vect("Data/CountryBoundaries/MCEPB.gpkg")                                    # Area of Interest (any polygon where richness needs to be estimated)                                    
AOI1 <- buffer(AOI1, width = 1000)                                                    # Buffer if required
AOI2 <- vect("Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp")
AOI3 <- vect("Data/Protected_Areas/Programas/Mosaicos/Mosaicos.shp")
AOI4 <- vect("Data/Protected_Areas/Programas/Supermosaicos/Supermosaicos.shp")
AOI5 <- vect("Data/Protected_Areas/ACUS_Nacional/ACUS_Nacional_20251231.shp") 
AOI6 <- vect("Data/Protected_Areas/ACUS_Subnacional/ACUS_Subnacional_20251231.shp")


ranges <- vect(
  "Data/Ranges/BIRDS_HBW_Birdlife/species/BOTW_2025.gpkg", layer = "all_species"    # Species ranges
)

layers <- list(
  country     = AOI1,
  pa          = AOI2,
  mosaic      = AOI3,
  supermosaic = AOI4,
  acus_nal    = AOI5,
  acus_subnal = AOI6
)

id_fields <- list(
  country     = "COUNTRY",     # column in countries_sv that identifies each polygon
  pa          = "Nombre_1",
  mosaic      = "Nombre",
  supermosaic = "Nombre",
  acus_nal    = "Desig",
  acus_subnal = "Desig"
)

out <- RANGES_MULTI(ranges    = ranges,
                    spp_name  = ranges$sci_name,
                    layers    = layers,
                    id_fields = id_fields)

# # Access results:
out$summary                          # quick overview table
out$by_layer$country$richness        # SpatVector: countries with richness column
out$by_layer$pa$spp_pa_df            # long table: species x PA
out$by_layer$mosaic$aoi_ranges       # ranges touching any mosaic
out$all_spp_pa                       # all layers combined in one long table

# # Plot richness for any layer:
# plot(out$by_layer$country$richness, "richness")
# plot(out$by_layer$pa$richness,      "richness")
#
# # Add a new layer anytime — just append to the list:
# layers$ramsar <- ramsar_sv
# id_fields$ramsar <- "NAME"