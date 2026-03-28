library(tidyverse)
library(sf)
library(leaflet)
library(plotly)
library(viridis)
library(janitor)
library(echarts4r)
library(stringi)
library(data.table)
library(terra)

normalize_names <- function(x) {
  stringi::stri_trans_general(x, "Latin-ASCII") |> trimws()
}

sf::sf_use_s2(FALSE)

# ─────────────────────────────────────────────────────────────────────────────
# RANGE SIZE THRESHOLDS (km²)
# ─────────────────────────────────────────────────────────────────────────────
RANGE_THRESHOLDS <- list(
  all             = Inf,
  small           = 100000,   # < 100,000 km²
  range_restricted = 50000    # < 50,000 km²
)

RANGE_LABELS <- c(
  all              = "All species",
  small            = "Small range",
  range_restricted = "Range-restricted"
)

# ─────────────────────────────────────────────────────────────────────────────
# LOAD MASTER BIRD RANGES (pre-computed intersection table)
# ─────────────────────────────────────────────────────────────────────────────
master_bird_ranges <- fread(
  "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/master_bird_ranges_3473.csv"
) |>
  clean_names() |>
  select(-ends_with("_y"), -any_of("source_x")) |>
  rename_with(~ str_remove(.x, "_x$")) |>
  rename(iucn = category) |>
  mutate(
    # ── Normalize keys first — normalize_names handles ASCII + trim ───────
    poly_id          = normalize_names(poly_id),
    pais             = normalize_names(pais),
    # ── Type coercions ────────────────────────────────────────────────────
    population_trend = if_else(is.na(population_trend), "Unknown", population_trend),
    migration = if_else(is.na(migration) | migration == "", "Unknown", migration),
    endemic          = as.logical(endemic),
    range_area_km2   = replace_na(as.numeric(range_area_km2), 0),
    seasonal         = as.integer(seasonal),
    # ── Empty pais → NA ───────────────────────────────────────────────────
    pais             = if_else(pais == "" | is.na(pais), NA_character_, pais),
    # ── IUCN grouping ─────────────────────────────────────────────────────
    iucn_group = case_when(
      iucn %in% c("CR", "EN", "VU") ~ "Threatened",
      iucn == "NT"                   ~ "Near Threatened",
      iucn == "LC"                   ~ "Least Concern",
      iucn == "DD"                   ~ "Data Deficient",
      TRUE                           ~ NA_character_
    )
  ) |>
  filter(origin == 1, presence == 1, seasonal <= 3)

master_bird_ranges <- master_bird_ranges |>
  mutate(poly_id = normalize_names(poly_id))

master_bird_ranges <- master_bird_ranges |> filter(origin == 1, presence == 1, seasonal <= 3)

#_______________________________

# range_lookup <- master_bird_ranges |>
#   dplyr::distinct(sci_name, range_area_km2) |>
#   dplyr::rename(sci_name.x = sci_name)
# 
# BIRD_occur2 <- BIRD_occur |>
#   dplyr::select(-range_area_km2) |>   # drop the NA placeholder
#   dplyr::left_join(range_lookup, by = "sci_name.x")

# ─────────────────────────────────────────────────────────────────────────────
# LOAD OCCURRENCE DATA
# ─────────────────────────────────────────────────────────────────────────────

BIRD_occur <- data.table::fread(
  "Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_AOI.csv"
) |>
  dplyr::mutate(
    migration = if_else(is.na(migration) | migration == "", "Unknown", migration),
    population_trend = if_else(is.na(population_trend), "Unknown", population_trend),
    # ── Normalize keys ────────────────────────────────────────────────────
    poly_id        = normalize_names(poly_id),
    pais           = normalize_names(pais),
    # ── Align column names with ranges ───────────────────────────────────
    sci_name       = scientific_name,
    range_area_km2 = NA_real_,
    # ── Empty pais → NA ───────────────────────────────────────────────────
    pais           = if_else(pais == "" | is.na(pais), NA_character_, pais)
  )

# ─────────────────────────────────────────────────────────────────────────────
# DATA SOURCES
# ─────────────────────────────────────────────────────────────────────────────
bird_data_sources <- list(
  range = master_bird_ranges,
  occ   = BIRD_occur
)

# ─────────────────────────────────────────────────────────────────────────────
# SPATIAL LAYER LOADER — reusable helper
# ─────────────────────────────────────────────────────────────────────────────
load_layer <- function(path) {
  lyr <- st_read(path, quiet = TRUE) |>
    clean_names() |>
    st_zm(drop = TRUE) |>          # drop M/Z coordinates
    st_make_valid()
  lyr <- lyr[!st_is_empty(lyr), ]
  lyr |>
    st_transform(3857) |>
    st_simplify(dTolerance = 1000) |>
    st_transform(4326)
}

# ─────────────────────────────────────────────────────────────────────────────
# LOAD ALL SPATIAL LAYERS
# ─────────────────────────────────────────────────────────────────────────────
countries_sf <- load_layer("Data/CountryBoundaries/MCEPB.gpkg")|>
  mutate(
    country = normalize_names(country),
    pais     = normalize_names(pais)
  )
pa_sf <- load_layer("Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp") |>
  mutate(
    nombre_1 = normalize_names(nombre_1),
    pais     = normalize_names(pais)
  )

programs_sf <- load_layer("Data/Protected_Areas/Programas/Programas.gpkg") |>
  dplyr::mutate(nombre = normalize_names(nombre),
                pais     = normalize_names(pais)
                )

potenciales_sf  <- load_layer("Data/Protected_Areas/Potenciales/Potenciales_2026_2030.shp")|>
  mutate(nombre = normalize_names(nombre),
         pais     = normalize_names(pais)
         )

wdpa_sf  <- load_layer("Data/Protected_Areas/WDPA/WDPA_MCEPB.shp")|>
  mutate(name = normalize_names(name),
         pais     = normalize_names(pais)
         )


# Unique integer ID for every polygon in every layer
countries_sf$ca_id    <- seq_len(nrow(countries_sf))
pa_sf$ca_id           <- seq_len(nrow(pa_sf))
programs_sf$ca_id      <- seq_len(nrow(programs_sf))
potenciales_sf$ca_id  <- seq_len(nrow(potenciales_sf))
wdpa_sf$ca_id  <- seq_len(nrow(wdpa_sf))

# ─────────────────────────────────────────────────────────────────────────────
# LAYER CONFIG
# To add a new layer: append one list() entry here — nothing else changes.
# poly_col : column used as polygon ID in the intersection table
# name_col : human-readable label column in the sf object
# ─────────────────────────────────────────────────────────────────────────────
LAYER_CONFIG <- list(
  list(id = "country",     label = "Countries",             sf = countries_sf,
       poly_col = "country",  name_col = "country"),
  list(id = "pa",          label = "Protected Areas (NCI)", sf = pa_sf,
       poly_col = "nombre_1", name_col = "nombre_1"),
  list(id = "programs",      label = "Programs",               sf = programs_sf,
       poly_col = "nombre",   name_col = "nombre"),
  list(id = "potenciales", label = "Projected 2030",     sf = potenciales_sf,
       poly_col = "nombre",   name_col = "nombre"),
 list(id = "wdpa", label = "WDPA",     sf = wdpa_sf,
      poly_col = "name",   name_col = "name")
)

LAYER_IDS    <- sapply(LAYER_CONFIG, `[[`, "id")
LAYER_LABELS <- setNames(sapply(LAYER_CONFIG, `[[`, "label"), LAYER_IDS)

# ── Convenience accessors ─────────────────────────────────────────────────────
get_layer_cfg <- function(layer_id) {
  LAYER_CONFIG[sapply(LAYER_CONFIG, `[[`, "id") == layer_id][[1]]
}

get_layer_sf <- function(layer_id) {
  get_layer_cfg(layer_id)$sf
}

# ─────────────────────────────────────────────────────────────────────────────
# HELPER: filter master intersection table
# ─────────────────────────────────────────────────────────────────────────────
filter_ranges <- function(df,
                          layer_id        = "pa",
                          range_filter    = "all",
                          endemic_only    = FALSE,
                          #seasonal_filter = "all",
                          iucn_sel        = "All") {
  
  out <- df |> filter(layer == layer_id)
  
  if (range_filter != "all") {
    thresh <- RANGE_THRESHOLDS[[range_filter]]
    out    <- out |> filter(range_area_km2 < thresh)
  }
  
  if (endemic_only) out <- out |> filter(endemic == TRUE)
  if (iucn_sel != "All") out <- out |> filter(iucn_group == iucn_sel)
  
  out
}
