require(dplyr)
require(terra)
require(data.table)

#______________________________________________________________________________
# GENERALIZED MULTI-LAYER SPECIES RICHNESS INTERSECTION
#______________________________________________________________________________
# ranges    : SpatVector of species ranges (must have sci_name column)
# spp_name  : character vector of species names (same order as ranges)
# layers    : named list of SpatVectors
# id_fields : named list of column names to use as polygon ID per layer
#______________________________________________________________________________

RANGES_MULTI <- function(ranges, spp_name, layers, id_fields = NULL) {
  
  # Attach species names to ranges if not already there
  if (!"sci_name" %in% names(ranges)) {
    ranges$sci_name <- spp_name
  }
  
  # ── Convert ranges to data.frame ONCE ─────────────────────────────────────
  message("Preparing ranges data...")
  ranges_df <- as.data.frame(ranges)
  ranges_df$range_idx <- seq_len(nrow(ranges_df))
  data.table::setDT(ranges_df)
  
  results <- lapply(names(layers), function(layer_name) {
    
    message("Processing layer: ", layer_name)
    lyr <- layers[[layer_name]]
    
    id_col <- if (!is.null(id_fields[[layer_name]])) id_fields[[layer_name]] else NULL
    
    if (is.null(id_col) || !id_col %in% names(lyr)) {
      lyr$ca_id <- seq_len(nrow(lyr))
      id_col    <- "ca_id"
    }
    
    # ── Convert lyr to data.frame ONCE per layer ───────────────────────────── 
    lyr_df_full <- data.table::as.data.table(as.data.frame(lyr))
    
    # ── Intersection ──────────────────────────────────────────────────────────
    rel <- terra::relate(ranges, lyr, relation = "intersects")
    idx <- which(rel, arr.ind = TRUE)
    
    if (nrow(idx) == 0) {
      message("  No intersections found for layer: ", layer_name)
      return(list(richness = NULL, spp_pa_df = NULL, aoi_ranges = NULL))
    }
    
    # ── Long table: range columns + polygon id ────────────────────────────────
    rel_dt <- data.table::data.table(
      range_idx = idx[, 1],
      poly_idx  = idx[, 2]
    )
    
    # Join range attributes
    rel_dt <- merge(rel_dt, ranges_df, by = "range_idx", allow.cartesian = TRUE)
    
    # Add poly_id — only id_col from lyr, not all polygon attributes
    poly_ids <- lyr_df_full[[id_col]][rel_dt$poly_idx]
    rel_dt[, poly_id := poly_ids]
    rel_dt[, layer   := layer_name]
    
    # ── Species richness per polygon ──────────────────────────────────────────
    richness_dt <- rel_dt[
      !is.na(poly_id),
      .(
        richness = data.table::uniqueN(sci_name),
        spp_list = paste(sort(unique(sci_name)), collapse = "; ")
      ),
      by = poly_id
    ]
    data.table::setnames(richness_dt, "poly_id", id_col)
    
    # ── Join area and country from spatial layer ───────────────────────────────
    area_cols <- intersect(
      c(id_col, "area_sqkm", "area_ha", "pais", "country"),
      names(lyr_df_full)
    )
    lyr_area <- lyr_df_full[, .SD, .SDcols = area_cols]
    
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
    
    # ── Full species x polygon table ──────────────────────────────────────────
    # Only range attributes + poly_id + layer (no polygon shapefile columns)
    rel_dt[, richness_in_polygon := data.table::uniqueN(sci_name), by = poly_id]
    
    richness_for_join <- data.table::copy(richness_dt)
    data.table::setnames(richness_for_join, id_col, "poly_id")
    
    spp_pa_df <- merge(rel_dt, richness_for_join,
                       by = "poly_id", suffixes = c("", "_agg"),
                       all.x = TRUE, allow.cartesian = TRUE)
    
    # ── Spatial polygons with richness joined back ────────────────────────────
    lyr_out       <- merge(lyr, as.data.frame(richness_dt), by = id_col, all.x = TRUE)
    terra::values(lyr_out)$richness[is.na(terra::values(lyr_out)$richness)] <- 0
    lyr_out$layer <- layer_name
    
    # ── Ranges that intersect this layer ─────────────────────────────────────
    hit_range_idx <- unique(idx[, 1])
    aoi_ranges    <- ranges[hit_range_idx]
    
    message("  ", layer_name, ": ", data.table::uniqueN(rel_dt$sci_name),
            " species across ", data.table::uniqueN(rel_dt$poly_id), " polygons")
    
    list(
      richness   = lyr_out,
      spp_pa_df  = as.data.frame(spp_pa_df),
      aoi_ranges = aoi_ranges
    )
  })
  
  names(results) <- names(layers)
  
  # ── Combined long table across all layers ─────────────────────────────────
  all_spp_pa <- data.table::rbindlist(
    lapply(results, `[[`, "spp_pa_df"), fill = TRUE)
  
  # ── Summary ───────────────────────────────────────────────────────────────
  summary_tbl <- all_spp_pa[, .(
    n_polygons = data.table::uniqueN(poly_id),
    n_species  = data.table::uniqueN(sci_name)
  ), by = layer]
  
  message("\n── Summary ──────────────────────────────")
  print(summary_tbl)
  
  return(list(
    by_layer   = results,
    all_spp_pa = as.data.frame(all_spp_pa),
    summary    = as.data.frame(summary_tbl)
  ))
}


#______________________________________________________________________________
# USAGE
#______________________________________________________________________________
setwd("D:/Projects2026/NCI_2026")
require(stringr)


AOI1 <- vect("Data/CountryBoundaries/MCEPB.gpkg")                                    # Area of Interest (any polygon where richness needs to be estimated)                                    
AOI1 <- buffer(AOI1, width = 1000)                                                    # Buffer if required
AOI2 <- vect("Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp")
AOI3 <- vect("Data/Protected_Areas/Programas/Programas.gpkg")
AOI4 <- vect("Data/Protected_Areas/Potenciales/Potenciales_2026_2030.shp")
AOI5 <- vect("Data/Protected_Areas/WDPA/WDPA_MCEPB.shp")


add_area <- function(sv, crs = "EPSG:6933") {
  areas <- expanse(project(sv, crs), unit = "m")
  sv$area_sqkm <- round(areas / 1e6, 2)
  sv$area_ha   <- round(areas / 1e4, 1)
  sv
}

AOI1    <- add_area(AOI1)
AOI2           <- add_area(AOI2)
AOI3      <- add_area(AOI3)
AOI4  <- add_area(AOI4)
AOI5     <- add_area(AOI5)



ranges <- vect(
  "Data/Ranges/BIRDS_HBW_Birdlife/species/BOTW_2025.gpkg", layer = "all_species"    # Species ranges
)

layers <- list(
  country     = AOI1,
  pa          = AOI2,
  programs    = AOI3,
  potenciales = AOI4,
  wdpa        = AOI5
  
)

id_fields <- list(
  country     = "COUNTRY",     # column in countries_sv that identifies each polygon
  pa          = "Nombre_1",
  programs      = "Nombre",
  potenciales = "Nombre",
  wdpa        = "NAME"
)

out <- RANGES_MULTI(ranges    = ranges,
                    spp_name  = ranges$sci_name,
                    layers    = layers,
                    id_fields = id_fields)

# # Access results:
summ<-out$summary                          # quick overview table
cr<-out$by_layer$country$richness       # SpatVector: countries with richness column
par<-out$by_layer$pa$spp_pa_df            # long table: species x PA
mr<-out$by_layer$mosaic$aoi_ranges       # ranges touching any mosaic
full<-out$all_spp_pa                       # all layers combined in one long table

full<-full%>% 
  select(-id, -sisid, -source, -compiler, -data_sens, -sens_comm,
         -dist_comm, -tax_comm, -generalisd, -citation, -yrcompiled,
         -yrmodified, -version)

# # Plot richness for any layer:
plot(out$by_layer$country$richness, "richness")
plot(out$by_layer$pa$richness,      "richness")
#
# # Add a new layer anytime — just append to the list:
# layers$ramsar <- ramsar_sv
# id_fields$ramsar <- "NAME"

write.csv(full, "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/BOTW_3473_multi.csv", fileEncoding = "latin1")

#####
full<-read.csv("Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/BOTW_3473_multi.csv", fileEncoding = "latin1")

HBW_ALL_MCEPB_FULL3<-read.csv("Data/Lists/List of Birds/HBW_AVILIST_MCEPB_3473.csv")

fam<-read.csv("Data/Lists/List of Birds/family_eng_names.csv")


HBW_ALL_MCEPB_FULL3<-HBW_ALL_MCEPB_FULL3%>%
  left_join(fam%>%
              distinct(sci_name, .keep_all = TRUE), 
            by= 'sci_name')

master_bird_ranges <- full%>%
  left_join(HBW_ALL_MCEPB_FULL3, by= c("sci_name", "presence", "origin","seasonal"),
            relationship = "many-to-many")




master_bird_ranges <- master_bird_ranges |>
  mutate(across(where(is.list), ~ sapply(., function(x) paste(x, collapse = "; ")))) |>
  mutate(across(where(is.character), ~ str_replace_all(.x, "\n|\r", " "))) # remove any newlines

fwrite(
  master_bird_ranges,
  "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/master_bird_ranges_3473.csv",
  bom = TRUE
)

matrix_df <- master_bird_ranges %>%  
  filter(seasonal>1)%>% # presence = 1
  distinct(sci_name, layer) %>% 
  mutate(value = 1) %>%     
  pivot_wider(
    names_from = layer,
    values_from = value,
    values_fill = 0)

readr::write_csv(
  matrix_df,
  "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/migratory.csv"
)
