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
  
  # Attach species names to ranges if not already there
  if (!"sci_name" %in% names(ranges)) {
    ranges$sci_name <- spp_name
  }
  
  # Convert ranges attributes to data.frame ONCE — reused in every layer
  ranges_df <- as.data.frame(ranges)
  ranges_df$range_idx <- seq_len(nrow(ranges))
  
  results <- lapply(names(layers), function(layer_name) {
    
    message("Processing layer: ", layer_name)
    lyr <- layers[[layer_name]]
    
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
      return(list(richness = NULL, spp_pa_df = NULL, aoi_ranges = NULL))
    }
    
    # ── Long table: ALL range columns + polygon id ────────────────────────────
    rel_df <- data.frame(
      range_idx = idx[, 1],
      poly_idx  = idx[, 2]
    ) %>%
      left_join(ranges_df, by = "range_idx") %>%
      mutate(
        poly_id = as.data.frame(lyr)[[id_col]][poly_idx],
        layer   = layer_name
      )
    
    # ── Species richness per polygon ──────────────────────────────────────────
    richness_df <- rel_df %>%
      group_by(poly_id) %>%
      summarise(
        richness = n_distinct(sci_name),
        spp_list = paste(sort(unique(sci_name)), collapse = "; "),
        .groups  = "drop"
      ) %>%
      rename(!!id_col := poly_id)
    
    # ── Join area and country from spatial layer ───────────────────────────────
    lyr_df <- as.data.frame(lyr) %>%
      dplyr::select(
        all_of(id_col),
        dplyr::any_of(c("area_sqkm", "area_ha", "pais", "country"))
      ) %>%
      # normalize country column to pais if needed
      dplyr::mutate(
        pais = dplyr::coalesce(
          if ("pais"    %in% names(.)) pais    else NA_character_,
          if ("country" %in% names(.)) country else NA_character_
        )
      ) %>%
      dplyr::select(-dplyr::any_of("country"))
    
    richness_df <- richness_df %>%
      dplyr::left_join(lyr_df, by = id_col)
    
    # ── Richness per area ─────────────────────────────────────────────────────
    richness_df <- richness_df %>%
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
    sar_data <- richness_df %>%
      dplyr::filter(!is.na(area_sqkm), area_sqkm > 0, richness > 0) %>%
      dplyr::mutate(
        log_area     = log10(area_sqkm + 1),
        log_richness = log10(richness  + 1)
      )
    
    if (nrow(sar_data) > 2) {
      sar_model <- lm(log_richness ~ log_area, data = sar_data)
      
      richness_df <- richness_df %>%
        dplyr::mutate(
          log_area           = log10(area_sqkm + 1),
          richness_expected  = 10^predict(sar_model, newdata = data.frame(log_area = log10(area_sqkm + 1))),
          biodiv_surplus     = round(richness - richness_expected, 2),
          biodiv_surplus_std = round(scale(richness - richness_expected)[, 1], 3)
        ) %>%
        dplyr::select(-log_area)
    } else {
      richness_df <- richness_df %>%
        dplyr::mutate(
          richness_expected  = NA_real_,
          biodiv_surplus     = NA_real_,
          biodiv_surplus_std = NA_real_
        )
    }
    
    # ── Richness as % of country max ──────────────────────────────────────────
    if ("pais" %in% names(richness_df)) {
      richness_df <- richness_df %>%
        dplyr::group_by(pais) %>%
        dplyr::mutate(
          richness_pct_country = round(richness / max(richness, na.rm = TRUE) * 100, 1)
        ) %>%
        dplyr::ungroup()
    } else {
      richness_df <- richness_df %>%
        dplyr::mutate(richness_pct_country = NA_real_)
    }
    
    # ── Full species x polygon table with polygon attributes ──────────────────
    spp_pa_df <- rel_df %>%
      group_by(poly_id) %>%
      mutate(richness_in_polygon = n_distinct(sci_name)) %>%
      ungroup() %>%
      left_join(
        as.data.frame(lyr) %>% mutate(poly_id = as.data.frame(lyr)[[id_col]]),
        by = "poly_id", relationship = "many-to-many"
      ) %>%
      # Join normalized richness metrics back in
      dplyr::left_join(
        richness_df |> dplyr::rename(poly_id = !!id_col),
        by     = "poly_id",
        suffix = c("", "_agg")
      )
    
    # ── Spatial polygons with richness joined back ────────────────────────────
    lyr_out       <- merge(lyr, richness_df, by = id_col, all.x = TRUE)
    values(lyr_out)$richness[is.na(values(lyr_out)$richness)] <- 0
    lyr_out$layer <- layer_name
    
    # ── Ranges that intersect this layer ─────────────────────────────────────
    hit_range_idx <- unique(idx[, 1])
    aoi_ranges    <- ranges[hit_range_idx]
    
    message("  ", layer_name, ": ", n_distinct(rel_df$sci_name),
            " species across ", n_distinct(rel_df$poly_id), " polygons")
    
    list(
      richness   = lyr_out,
      spp_pa_df  = spp_pa_df,
      aoi_ranges = aoi_ranges
    )
  })
  
  names(results) <- names(layers)
  
  # ── Combined long table across all layers ─────────────────────────────────
  all_spp_pa <- bind_rows(lapply(results, `[[`, "spp_pa_df"))
  
  # ── Summary ───────────────────────────────────────────────────────────────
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
    by_layer   = results,
    all_spp_pa = all_spp_pa,
    summary    = summary_tbl
  ))
}

#______________________________________________________________________________
# USAGE
#______________________________________________________________________________
setwd("D:/Projects2026/NCI_2026")
require(stringr)


AOI1 <- vect("Data/CountryBoundaries/MCEPB.gpkg")                                    # Area of Interest (any polygon where richness needs to be estimated)                                    
AOI1 <- buffer(AOI1, width = 1000)                                                    # Buffer if required
AOI1$pais <- AOI1$COUNTRY

AOI2 <- vect("Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp")
AOI2$pais <- AOI2$`País`

AOI3 <- vect("Data/Protected_Areas/Programas/Programas.gpkg")

AOI4 <- vect("Data/Protected_Areas/Potenciales/Potenciales_2026_2030.shp")
AOI4$pais <- AOI4$Pais

iso_lookup <- c(
  COL = "Colombia", ECU = "Ecuador", PER = "Peru",
  BOL = "Bolivia",  MEX = "Mexico")
AOI5 <- vect("Data/Protected_Areas/WDPA/WDPA_MCEPB.shp")
unique(AOI5$ISO3)   # run this first to see what codes you actually have
AOI5$pais <- iso_lookup[AOI5$ISO3]


# ── Align CRS first ───────────────────────────────────────────────────────────
if (!terra::same.crs(AOI3, AOI1)) AOI1 <- terra::project(AOI1, terra::crs(AOI3))

# ── Spatial join: for each AOI3 polygon, find which AOI1 country it overlaps most ──
# relate() gives us the intersection matrix
rel <- terra::relate(AOI3, AOI1, relation = "intersects")
idx <- which(rel, arr.ind = TRUE)  # [,1] = AOI3 row, [,2] = AOI1 row

if (nrow(idx) > 0) {
  # If an AOI3 polygon touches multiple countries, pick the one with largest overlap
  overlap_df <- data.frame(
    aoi3_idx = idx[, 1],
    aoi1_idx = idx[, 2]
  )
  
  # Compute actual intersection area to pick dominant country
  overlap_df$area <- sapply(seq_len(nrow(idx)), function(i) {
    inter <- terra::intersect(AOI3[idx[i, 1]], AOI1[idx[i, 2]])
    if (is.null(inter) || nrow(inter) == 0) return(0)
    sum(terra::expanse(inter, unit = "km"))
  })
  
  # For each AOI3 polygon, keep the country with the largest overlap
  best_match <- overlap_df %>%
    dplyr::group_by(aoi3_idx) %>%
    dplyr::slice_max(area, n = 1, with_ties = FALSE) %>%
    dplyr::ungroup()
  
  # Pull country name from AOI1
  AOI3$pais <- NA_character_
  AOI3$pais[best_match$aoi3_idx] <- AOI1$COUNTRY[best_match$aoi1_idx]
} else {
  warning("No intersections found between AOI3 and AOI1 — check CRS and extents")
}

# ── Verify ────────────────────────────────────────────────────────────────────
table(AOI3$pais, useNA = "always")


normalize_pais <- function(x) {
  dplyr::case_when(
    # Colombia
    x %in% c("Colombia", "COLOMBIA", "Col", "COL") ~ "Colombia",
    # Ecuador
    x %in% c("Ecuador", "ECUADOR", "Ec", "ECU") ~ "Ecuador",
    # Peru
    x %in% c("Peru", "Perú", "PERU", "PERÚ", "PER") ~ "Peru",
    # Bolivia
    x %in% c("Bolivia", "BOLIVIA", "BOL") ~ "Bolivia",
    # Venezuela
    x %in% c("Venezuela", "VENEZUELA", "VEN") ~ "Venezuela",
    # Brazil
    x %in% c("Brazil", "Brasil", "BRAZIL", "BRASIL", "BRA") ~ "Brazil",
    # fallback — keeps value but flags it so you know to add a rule
    TRUE ~ x
  )
}

AOI1$pais <- normalize_pais(AOI1$pais)
AOI2$pais <- normalize_pais(AOI2$pais)
AOI3$pais <- normalize_pais(AOI3$pais)
AOI4$pais <- normalize_pais(AOI4$pais)
AOI5$pais <- normalize_pais(AOI5$pais)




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
AOI6     <- add_area(AOI6)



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

readr::write_csv(
  master_bird_ranges,
  "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/master_bird_ranges_3473.csv"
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
