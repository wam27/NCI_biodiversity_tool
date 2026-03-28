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
    poly_id          = normalize_names(poly_id),
    pais             = normalize_names(pais),
    population_trend = if_else(is.na(population_trend), "Unknown", population_trend),
    migration        = if_else(is.na(migration) | migration == "", "Unknown", migration),
    endemic          = as.logical(endemic),
    range_area_km2   = replace_na(as.numeric(range_area_km2), 0),
    seasonal         = as.integer(seasonal),
    pais             = if_else(pais == "" | is.na(pais), NA_character_, pais),
    iucn_group = case_when(
      iucn %in% c("CR", "EN", "VU") ~ "Threatened",
      iucn == "NT"                   ~ "Near Threatened",
      iucn == "LC"                   ~ "Least Concern",
      iucn == "DD"                   ~ "Data Deficient",
      TRUE                           ~ NA_character_
    )
  ) |>
  filter(origin == 1, presence == 1, seasonal <= 3)

# ─────────────────────────────────────────────────────────────────────────────
# LOAD OCCURRENCE DATA
# ─────────────────────────────────────────────────────────────────────────────
BIRD_occur <- data.table::fread(
  "Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_AOI.csv"
) |>
  dplyr::mutate(
    migration        = if_else(is.na(migration) | migration == "", "Unknown", migration),
    population_trend = if_else(is.na(population_trend), "Unknown", population_trend),
    poly_id          = normalize_names(poly_id),
    pais             = normalize_names(pais),
    sci_name         = scientific_name,
    range_area_km2   = NA_real_,
    pais             = if_else(pais == "" | is.na(pais), NA_character_, pais)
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
    st_zm(drop = TRUE) |>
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
countries_sf <- load_layer("Data/CountryBoundaries/MCEPB.gpkg") |>
  mutate(
    country = normalize_names(country),
    pais    = normalize_names(pais)
  )

pa_sf <- load_layer("Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp") |>
  mutate(
    nombre_1 = normalize_names(nombre_1),
    pais     = normalize_names(pais)
  )

programs_sf <- load_layer("Data/Protected_Areas/Programas/Programas.gpkg") |>
  mutate(
    nombre = normalize_names(nombre),
    pais   = normalize_names(pais)
  )

potenciales_sf <- load_layer("Data/Protected_Areas/Potenciales/Potenciales_2026_2030.shp") |>
  mutate(
    nombre = normalize_names(nombre),
    pais   = normalize_names(pais)
  )

wdpa_sf <- load_layer("Data/Protected_Areas/WDPA/WDPA_MCEPB.shp") |>
  mutate(
    name = normalize_names(name),
    pais = normalize_names(pais)
  )

# Unique integer ID for every polygon in every layer
countries_sf$ca_id    <- seq_len(nrow(countries_sf))
pa_sf$ca_id           <- seq_len(nrow(pa_sf))
programs_sf$ca_id     <- seq_len(nrow(programs_sf))
potenciales_sf$ca_id  <- seq_len(nrow(potenciales_sf))
wdpa_sf$ca_id         <- seq_len(nrow(wdpa_sf))

# ─────────────────────────────────────────────────────────────────────────────
# LAYER CONFIG
# ─────────────────────────────────────────────────────────────────────────────
LAYER_CONFIG <- list(
  list(id = "country",     label = "Countries",             sf = countries_sf,
       poly_col = "country",  name_col = "country"),
  list(id = "pa",          label = "Protected Areas (NCI)", sf = pa_sf,
       poly_col = "nombre_1", name_col = "nombre_1"),
  list(id = "programs",    label = "Programs",              sf = programs_sf,
       poly_col = "nombre",   name_col = "nombre"),
  list(id = "potenciales", label = "Projected 2030",        sf = potenciales_sf,
       poly_col = "nombre",   name_col = "nombre"),
  list(id = "wdpa",        label = "WDPA",                  sf = wdpa_sf,
       poly_col = "name",     name_col = "name")
)

LAYER_IDS    <- sapply(LAYER_CONFIG, `[[`, "id")
LAYER_LABELS <- setNames(sapply(LAYER_CONFIG, `[[`, "label"), LAYER_IDS)

get_layer_cfg <- function(layer_id) {
  LAYER_CONFIG[sapply(LAYER_CONFIG, `[[`, "id") == layer_id][[1]]
}

get_layer_sf <- function(layer_id) {
  get_layer_cfg(layer_id)$sf
}

# ─────────────────────────────────────────────────────────────────────────────
# PRE-COMPUTE WDPA SPECIES STATS (once per data source)
# These are keyed by data source so we only recompute when switching range/occ.
# Each module slices the column it needs.
# ─────────────────────────────────────────────────────────────────────────────
compute_wdpa_stats <- function(bird_df) {
  wdpa_rows <- bird_df |> dplyr::filter(layer == "wdpa")
  wdpa_rows |>
    dplyr::group_by(poly_id) |>
    dplyr::summarise(
      richness   = dplyr::n_distinct(sci_name, na.rm = TRUE),
      threatened = dplyr::n_distinct(sci_name[iucn_group == "Threatened"], na.rm = TRUE),
      endemic    = dplyr::n_distinct(sci_name[!is.na(endemic) & endemic], na.rm = TRUE),
      .groups    = "drop"
    )
}

# Pre-compute for both data sources at startup
wdpa_stats_range <- compute_wdpa_stats(master_bird_ranges)
wdpa_stats_occ   <- compute_wdpa_stats(BIRD_occur)

# ─────────────────────────────────────────────────────────────────────────────
# SHARED WDPA OVERLAY STYLING (DRY — used by all modules)
# ─────────────────────────────────────────────────────────────────────────────
WDPA_LABEL_STYLE <- list(
  "background-color" = "rgba(13, 27, 42, 0.85)",
  "color"            = "#e0e0e0",
  "border-color"     = "rgba(79, 195, 247, 0.3)",
  "border-radius"    = "4px",
  "font-size"        = "12px"
)

# Add WDPA overlay to a leaflet map or proxy
# `wdpa_joined` must be wdpa_sf with a `stat_value` and `stat_label` column
add_wdpa_layer <- function(map_or_proxy, wdpa_joined, country_filter = "all") {
  overlay <- wdpa_joined
  if (country_filter != "all" && "pais" %in% names(overlay)) {
    overlay <- overlay |> dplyr::filter(pais == country_filter)
  }
  if (nrow(overlay) == 0) return(map_or_proxy)
  
  map_or_proxy |>
    clearGroup("wdpa_overlay") |>
    addPolygons(
      data         = overlay,
      group        = "wdpa_overlay",
      layerId      = paste0("wdpa_", overlay$ca_id),
      fillColor    = "#444444",
      fillOpacity  = 0.3,
      weight       = 0.5,
      color        = "#888888",
      label        = ~paste0(name, " (WDPA) \u2014 ", stat_value, " ", stat_label),
      labelOptions = labelOptions(style = WDPA_LABEL_STYLE)
    )
}

# Convenience: prepare wdpa_sf joined with a single stat column
prepare_wdpa_overlay <- function(wdpa_stats_df, stat_col, label_text) {
  wdpa_sf |>
    dplyr::left_join(
      wdpa_stats_df |> dplyr::select(poly_id, stat_value = !!rlang::sym(stat_col)),
      by = c("name" = "poly_id")
    ) |>
    dplyr::mutate(
      stat_value = tidyr::replace_na(stat_value, 0L),
      stat_label = label_text
    )
}

# ─────────────────────────────────────────────────────────────────────────────
# HELPER: filter master intersection table
# ─────────────────────────────────────────────────────────────────────────────
filter_ranges <- function(df,
                          layer_id     = "pa",
                          range_filter = "all",
                          endemic_only = FALSE,
                          iucn_sel     = "All") {
  
  out <- df |> filter(layer == layer_id)
  
  if (range_filter != "all") {
    thresh <- RANGE_THRESHOLDS[[range_filter]]
    out    <- out |> filter(range_area_km2 < thresh)
  }
  
  if (endemic_only) out <- out |> filter(endemic == TRUE)
  if (iucn_sel != "All") out <- out |> filter(iucn_group == iucn_sel)
  
  out
}

# ─────────────────────────────────────────────────────────────────────────────
# SHARED HELPERS (DRY — used across modules)
# ─────────────────────────────────────────────────────────────────────────────
SMALL_WORDS_ES <- c("de", "del", "la", "las", "los", "el", "y", "e", "a",
                     "en", "por", "para", "con", "sin", "al", "un", "una")

title_case_es <- function(x) {
  words <- strsplit(x, " ")[[1]]
  words <- purrr::imap_chr(words, function(w, i) {
    if (i == 1 || !tolower(w) %in% SMALL_WORDS_ES)
      paste0(toupper(substr(w, 1, 1)), tolower(substr(w, 2, nchar(w))))
    else
      tolower(w)
  })
  paste(words, collapse = " ")
}

make_initials <- function(name_vec) {
  sapply(name_vec, function(x) {
    words <- strsplit(trimws(x), "\\s+")[[1]]
    words <- words[!tolower(words) %in% SMALL_WORDS_ES]
    paste0(toupper(substr(words, 1, 1)), collapse = "")
  })
}
