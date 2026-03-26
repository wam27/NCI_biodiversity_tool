library(terra)
library(data.table)
library(stringr)
library(dplyr)


#-------------------------
# SET WORKING DIRECTORY
#-------------------------
setwd("D:/Projects2026/NCI_2026/")

source("Scripts/Git/NCI_biodiversity_tool/base//birds/points_multi.R")

AOI1 <- vect("Data/CountryBoundaries/MCEPB.gpkg")                                    # Area of Interest (any polygon where richness needs to be estimated)                                    
AOI1 <- buffer(AOI1, width = 1000)                                                    # Buffer if required
AOI1$pais <- AOI1$COUNTRY

AOI2 <- vect("Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp")
AOI2$pais <- AOI2$`País`

AOI3_layers <- vector_layers("Data/Protected_Areas/Programas/Programas.gpkg")
layer_list <- lapply(AOI3_layers, function(lyr) {
  vect("Data/Protected_Areas/Programas/Programas.gpkg", layer = lyr)
})

AOI3 <- do.call(rbind, layer_list)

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



occ_mcepb_full<-fread("Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_Master_full.csv")
occ_mcepb_full<-occ_mcepb_full%>%
  select(-family)%>%
  mutate(range_area_km2=NA_real_)


# ── Preprocess occ_mcepb_full before converting to SpatVector ────────────────
occ_clean <- occ_mcepb_full |>
  janitor::clean_names() |>
  dplyr::rename(
    iucn             = category
    # range_area_km2   = RR         # or whichever column holds range size
  ) |>
  dplyr::mutate(
    endemic          = as.logical(endemic),
    population_trend = dplyr::if_else(is.na(population_trend), "Unknown", population_trend),
    iucn_group = dplyr::case_when(
      iucn %in% c("CR","EN","VU") ~ "Threatened",
      iucn == "NT"                ~ "Near Threatened",
      iucn == "LC"                ~ "Least Concern",
      iucn == "DD"                ~ "Data Deficient",
      TRUE                        ~ NA_character_
    )
  )

# ── Convert to SpatVector ─────────────────────────────────────────────────────
occ_sv <- terra::vect(
  occ_clean,
  geom  = c("longitude", "latitude"),
  crs   = "EPSG:4326"
)

# ── Run intersection ──────────────────────────────────────────────────────────
results <- POINTS_MULTI(
  points     = occ_sv,
  #points_df  = occ_clean,
  layers     = list(
    country     = AOI1,
    pa          = AOI2,
    programs    = AOI3,
    potenciales = AOI4,
    wdpa= AOI5
  ),
  id_fields = list(
    country     = "COUNTRY",     # column in countries_sv that identifies each polygon
    pa          = "Nombre_1",
    programs      = "Nombre",
    potenciales = "Nombre",
    wdpa        = "NAME"
  ),
  extra_cols = NULL
)






full_occ<-results$all_spp_pa   
full_occ <- full_occ |>
  mutate(across(where(is.list), ~ sapply(., function(x) paste(x, collapse = "; ")))) |>
  mutate(across(where(is.character), ~ str_replace_all(.x, "\n|\r", " "))) # remove any newlines

fwrite(
  full_occ,
  "Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_AOI.csv",
  bom = TRUE
)



library(tidyr)
matrix_df <- full_occ %>%                  # presence = 1
  distinct(scientific_name, layer) %>%  # remove duplicates
  mutate(value = 1) %>%     
  pivot_wider(
    names_from = layer,
    values_from = value,
    values_fill = 0
  )

