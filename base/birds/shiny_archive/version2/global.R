library(tidyverse)
library(sf)
library(leaflet)
library(plotly)
library(viridis)
library(janitor)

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
master_bird_ranges <- read.csv(
  "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/master_bird_ranges_3473.csv",
  fileEncoding = "latin1"
) |>
  clean_names() |>
  select(-ends_with("_y"), -source_x) |>
  rename_with(~ str_remove(.x, "_x$")) |>
  rename(iucn = category) |>
  mutate(
    population_trend = if_else(is.na(population_trend), "Unknown", population_trend),
    endemic          = as.logical(endemic),
    range_area_km2   = as.numeric(range_area_km2),
    seasonal         = as.integer(seasonal)
  )

# ─────────────────────────────────────────────────────────────────────────────
# LOAD OCCURRENCE DATA
# ─────────────────────────────────────────────────────────────────────────────
BIRD_occur <- read.csv(
  "Docs/Report_supp/Birds/occ_NCI_ENM_2277.csv",
  fileEncoding = "latin1"
) |>
  rename(
    family_iucn = family,
    iucn        = X2024.IUCN.Red.List.category
  ) |>
  clean_names() |>
  mutate(
    population_trend = if_else(is.na(population_trend), "Unknown", population_trend),
    endemic          = as.logical(endemic)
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
countries_sf    <- load_layer("Data/CountryBoundaries/MCEPB.gpkg")
pa_sf           <- load_layer("Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp")
mosaics_sf      <- load_layer("Data/Protected_Areas/Programas/Mosaicos/Mosaicos.shp")
supermosaics_sf <- load_layer("Data/Protected_Areas/Programas/Supermosaicos/Supermosaicos.shp")
acus_nac_sf     <- load_layer("Data/Protected_Areas/ACUS_Nacional/ACUS_Nacional_20251231.shp")
acus_sub_sf     <- load_layer("Data/Protected_Areas/ACUS_Subnacional/ACUS_Subnacional_20251231.shp")
potenciales_sf  <- load_layer("Data/Protected_Areas/Potenciales/Potenciales_2026_2030.shp")


# Unique integer ID for every polygon in every layer
countries_sf$ca_id    <- seq_len(nrow(countries_sf))
pa_sf$ca_id           <- seq_len(nrow(pa_sf))
mosaics_sf$ca_id      <- seq_len(nrow(mosaics_sf))
supermosaics_sf$ca_id <- seq_len(nrow(supermosaics_sf))
acus_nac_sf$ca_id     <- seq_len(nrow(acus_nac_sf))
acus_sub_sf$ca_id     <- seq_len(nrow(acus_sub_sf))
potenciales_sf$ca_id  <- seq_len(nrow(potenciales_sf))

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
  list(id = "mosaic",      label = "Mosaics",               sf = mosaics_sf,
       poly_col = "nombre",   name_col = "nombre"),
  list(id = "supermosaic", label = "Supermosaics",          sf = supermosaics_sf,
       poly_col = "nombre",   name_col = "nombre"),
  list(id = "acus_nal",    label = "ACUS Nacional",         sf = acus_nac_sf,
       poly_col = "desig",    name_col = "desig"),
  list(id = "acus_subnal", label = "ACUS Subnacional",      sf = acus_sub_sf,
       poly_col = "desig",    name_col = "desig"),
  list(id = "potenciales", label = "Áreas Potenciales",     sf = potenciales_sf,
       poly_col = "nombre",   name_col = "nombre")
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
                          layer_id      = "pa",
                          range_filter  = "all",
                          endemic_only  = FALSE,
                          seasonal_filter = "all",
                          country_sel   = "All",
                          iucn_sel      = "All") {
  
  out <- df |> filter(layer == layer_id)
  
  if (range_filter != "all") {
    thresh <- RANGE_THRESHOLDS[[range_filter]]
    out    <- out |> filter(range_area_km2 < thresh)
  }
  
  if (seasonal_filter == "native")
    out <- out |> filter(origin == 1, presence == 1, seasonal <= 3)
  
  if (endemic_only)         out <- out |> filter(endemic == TRUE)
  if (country_sel != "All") out <- out |> filter(pais == country_sel)
  if (iucn_sel    != "All") out <- out |> filter(iucn  == iucn_sel)
  
  out
}
