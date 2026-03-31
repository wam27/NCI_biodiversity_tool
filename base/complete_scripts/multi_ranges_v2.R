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
  
  if (!"sci_name" %in% names(ranges)) ranges$sci_name <- spp_name
  
  # ── Minimal ranges table: only what's needed for intersections ─────────────
  message("Preparing ranges data...")
  # Keep ONLY sci_name + any id_fields you need — drop geometry columns early
  keep_cols <- unique(c("sci_name", "presence", "origin", "seasonal", unlist(id_fields)))
  ranges_df <- data.table::as.data.table(
    as.data.frame(ranges)[, intersect(keep_cols, names(as.data.frame(ranges))), drop = FALSE]
  )
  ranges_df[, range_idx := .I]
  
  results <- lapply(names(layers), function(layer_name) {
    
    message("Processing layer: ", layer_name)
    lyr    <- layers[[layer_name]]
    id_col <- if (!is.null(id_fields[[layer_name]]) &&
                  id_fields[[layer_name]] %in% names(lyr))
      id_fields[[layer_name]] else "ca_id"
    
    if (id_col == "ca_id") lyr$ca_id <- seq_len(nrow(lyr))
    
    # ── Only extract the columns you actually need from lyr ───────────────────
    area_cols <- intersect(c(id_col, "area_sqkm", "area_ha", "pais", "country"),
                           names(lyr))
    lyr_slim  <- data.table::as.data.table(as.data.frame(lyr)[, area_cols, drop = FALSE])
    lyr_slim <- unique(lyr_slim, by = id_col)  # add right after lyr_slim is created
    
    if ("country" %in% names(lyr_slim) && !"pais" %in% names(lyr_slim)) {
      data.table::setnames(lyr_slim, "country", "pais")
    } else if ("country" %in% names(lyr_slim)) {
      lyr_slim[, country := NULL]
    }
    
    # ── Intersection — only row indices, no data yet ──────────────────────────
    rel <- terra::relate(ranges, lyr, relation = "intersects")
    idx <- which(rel, arr.ind = TRUE)
    
    if (nrow(idx) == 0) {
      message("  No intersections found for: ", layer_name)
      return(list(richness = NULL, spp_pa_df = NULL, aoi_ranges = NULL))
    }
    
    # ── Minimal long table: just indices → resolve to IDs immediately ─────────
    rel_dt <- data.table::data.table(
      range_idx = idx[, 1],
      poly_id   = lyr_slim[[id_col]][idx[, 2]]   # resolve poly ID directly
    )
    
    range_cols <- intersect(c("range_idx", "sci_name", "presence", "origin", "seasonal"),
                            names(ranges_df))
    rel_dt <- merge(rel_dt, ranges_df[, .SD, .SDcols = range_cols], by = "range_idx")
    rel_dt[, range_idx := NULL]
    
    # ── Add area/country metadata to rel_dt ──────────────────────────────────
    rel_dt <- merge(rel_dt, lyr_slim, by.x = "poly_id", by.y = id_col, all.x = TRUE)
    
    data.table::setkey(rel_dt, poly_id, sci_name)
    rel_dt <- unique(rel_dt)  # dedup on all columns now
    
    # ── Species richness per polygon ──────────────────────────────────────────
    richness_dt <- rel_dt[, .(
      richness = data.table::uniqueN(sci_name),
      spp_list = paste(sort(unique(sci_name)), collapse = "; ")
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
    
    # ── spp_pa_df: keep it THIN — sci_name, poly_id, layer only ──────────────
    # Add layer tag and per-polygon richness count
    summary_cols <- intersect(
      c("poly_id", "richness", "pais", "biodiv_surplus", "richness_pct_country"),
      names(richness_dt)
    )
    # ── spp_pa_df ──────────────────────────────────────────────────────────────
    # FIX: include pais here — rel_dt already has it from the lyr_slim merge.
    #      Relying on summary_cols to recover it risks a .x/.y collision or silent drop.
    range_attr_cols <- intersect(c("sci_name", "presence", "origin", "seasonal", "pais"),
                                 names(rel_dt))
    spp_pa_df <- rel_dt[, c(range_attr_cols, "poly_id"), with = FALSE]
    spp_pa_df[, layer := layer_name]
    
    # FIX: remove "pais" from summary_cols — it's already on spp_pa_df from above
    summary_cols <- intersect(
      c("poly_id", "richness", "biodiv_surplus", "richness_pct_country"),  # <-- pais removed
      names(richness_dt)
    )
    spp_pa_df <- merge(spp_pa_df,
                       unique(richness_dt[, .SD, .SDcols = summary_cols], by = "poly_id"),
                       by = "poly_id", all.x = TRUE)
    
    # ── Spatial output: join richness back to layer ───────────────────────────
    # Rename poly_id back to id_col for the spatial join
    richness_out <- data.table::copy(richness_dt)
    data.table::setnames(richness_out, "poly_id", id_col)
    lyr_out       <- merge(lyr, as.data.frame(richness_out), by = id_col, all.x = TRUE)
    terra::values(lyr_out)$richness[is.na(terra::values(lyr_out)$richness)] <- 0
    lyr_out$layer <- layer_name
    
    # ── Ranges that intersect this layer ─────────────────────────────────────
    aoi_ranges <- ranges[unique(which(rel, arr.ind = TRUE)[, 1])]
    
    message("  ", layer_name, ": ", data.table::uniqueN(spp_pa_df$sci_name),
            " species across ", data.table::uniqueN(spp_pa_df$poly_id), " polygons")
    
    list(richness = lyr_out, spp_pa_df = as.data.frame(spp_pa_df), aoi_ranges = aoi_ranges)
  })
  
  names(results) <- names(layers)
  
  # ── Combined table — only needed columns ──────────────────────────────────
  all_spp_pa <- data.table::rbindlist(lapply(results, `[[`, "spp_pa_df"), fill = TRUE)
  
  summary_tbl <- all_spp_pa[, .(
    n_polygons = data.table::uniqueN(poly_id),
    n_species  = data.table::uniqueN(sci_name)
  ), by = layer]
  
  message("\n── Summary ──────────────────────────────")
  print(summary_tbl)
  
  return(list(by_layer = results, all_spp_pa = as.data.frame(all_spp_pa),
              summary   = as.data.frame(summary_tbl)))
}


#______________________________________________________________________________
# USAGE
#______________________________________________________________________________
setwd("D:/Projects2026/NCI_2026")
require(stringr)


AOI1 <- vect("Data/CountryBoundaries/MCEPB.gpkg")                                    # Area of Interest (any polygon where richness needs to be estimated)                                    
#AOI1 <- buffer(AOI1, width = 1000)                                                    # Buffer if required
AOI2 <- vect("Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp")
AOI3 <- vect("Data/Protected_Areas/Programas/Programas.gpkg")
AOI4 <- vect("Data/Protected_Areas/Potenciales/Potenciales_2026_2030.shp")
AOI5 <- vect("Data/Protected_Areas/WDPA/WDPA_MCEPB.shp")
AOI6 <- vect("Data/Protected_Areas/KBAsGlobal_2025_September_02/KBAsMCEPB_2025.shp")
# AOI6$pais<-AOI6$Country
# 
# 
# add_area <- function(sv, crs = "EPSG:6933") {
#   areas <- expanse(project(sv, crs), unit = "m")
#   sv$area_sqkm <- round(areas / 1e6, 2)
#   sv$area_ha   <- round(areas / 1e4, 1)
#   sv
# }
# 
# AOI1    <- add_area(AOI1)
# AOI2           <- add_area(AOI2)
#AOI3      <- add_area(AOI3)
# AOI4  <- add_area(AOI4)
# AOI6     <- add_area(AOI6)



ranges <- vect(
  "Data/Ranges/BIRDS_HBW_Birdlife/species/BOTW_2025.gpkg", layer = "all_species"    # Species ranges
)

layers <- list(
  country     = AOI1,
  pa          = AOI2,
  programs    = AOI3,
  potenciales = AOI4,
  wdpa        = AOI5,
  kba         = AOI6       
  
)

id_fields <- list(
  country     = "COUNTRY",     # column in countries_sv that identifies each polygon
  pa          = "Nombre_1",
  programs      = "Nombre",
  potenciales = "Nombre",
  wdpa        = "NAME",
  kba         = "NatName"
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
