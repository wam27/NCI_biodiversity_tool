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


# At the very top of global.R after libraries:
t0 <- proc.time()
message("=== STARTUP TIMING ===\n")

# ── SHARED MEMORY CACHE ────────────────────────────────────
# Data loaded once at server startup, shared across all users
# This prevents each new user from loading 1.8GB of data
options(shiny.maxRequestSize = 100*1024^2)

# Tell R to use the shared object cache
if (!exists("SHARED_DATA_LOADED")) {
  SHARED_DATA_LOADED <- TRUE
}

normalize_names <- function(x) {
  stringi::stri_trans_general(x, "Latin-ASCII") |> trimws()
}

sf::sf_use_s2(FALSE)

# ─────────────────────────────────────────────────────────────────────────────
# RANGE SIZE THRESHOLDS (km²)
# ─────────────────────────────────────────────────────────────────────────────
RANGE_THRESHOLDS <- list(
  all              = Inf,
  small            = 100000,
  range_restricted = 50000
)

RANGE_LABELS <- c(
  all              = "All species",
  small            = "Small range",
  range_restricted = "Range-restricted"
)

# ─────────────────────────────────────────────────────────────────────────────
# RICHNESS INDEX CONFIG — used only by Richness Map tab
# ─────────────────────────────────────────────────────────────────────────────
RICHNESS_INDEX_CHOICES <- c(
  "Species count"                  = "count",
  "Richness / km\u00B2"     = "log_richness_km2",
  "Conservation value"         = "biodiv_surplus_std"
)

RICHNESS_INDEX_LABELS <- c(
  count              = "Species count",
  log_richness_km2   = "Richness / km\u00B2",
  biodiv_surplus_std = "Conservation value"
)

RICHNESS_INDEX_SHORT <- c(
  count              = "spp",
  log_richness_km2   = "spp/km\u00B2",
  biodiv_surplus_std = "Conservation value"
)

# Polygon-level metric columns to pull from raw data (log is computed from these)
POLY_METRIC_COLS <- c("richness_per_km2", "biodiv_surplus_std")

# Format a richness index value for display
format_ri <- function(val, ri) {
  if (ri == "count") return(format(round(val), big.mark = ","))
  round(val, 2)
}

# ─────────────────────────────────────────────────────────────────────────────
# PALETTE HELPERS — sequential vs diverging per metric
# biodiv_surplus_std is diverging (centered on 0):
#   negative (underperformer) → neutral → positive (hotspot)
# Everything else is sequential.
# ─────────────────────────────────────────────────────────────────────────────
DIVERGING_INDICES <- c("biodiv_surplus_std")

# Log-density metrics: already log1p-transformed, use mako palette
LOG_DENSITY_INDICES <- c("log_richness_km2")

# Returns list(pal_fn, pal_leg_fn, domain, pos_vals)
make_palette <- function(all_vals, ri) {
  is_div     <- ri %in% DIVERGING_INDICES
  is_log_den <- ri %in% LOG_DENSITY_INDICES

  if (is_div) {
    # ── Diverging: symmetric around 0 ─────────────────────────────────────
    ok <- all_vals[is.finite(all_vals)]
    if (length(ok) == 0) ok <- c(-1, 1)
    abs_max <- max(abs(ok), na.rm = TRUE)
    if (abs_max == 0) abs_max <- 1
    domain <- c(-abs_max, abs_max)

    div_cols <- c("#2166ac", "#67a9cf", "#d1e5f0", "#f7f7f7",
                  "#fddbc7", "#ef8a62", "#b2182b")
    pal_fn     <- colorNumeric(div_cols, domain = domain, na.color = "transparent")
    pal_leg_fn <- colorNumeric(rev(div_cols), domain = domain, reverse = FALSE)
    pos_vals   <- ok

  } else if (is_log_den) {
    # ── Log-density: mako (dark blue → teal → light) ─────────────────────
    # Values are already log1p-transformed
    pos_vals <- all_vals[is.finite(all_vals) & all_vals > 0]
    if (length(pos_vals) == 0) pos_vals <- c(0, 1)
    r <- range(pos_vals, na.rm = TRUE)
    if (r[1] == r[2]) r <- c(r[1] - 1, r[2] + 1)
    domain <- r

    mako_cols <- viridisLite::mako(100, begin = 0.1, end = 0.9)
    pal_fn     <- colorNumeric(mako_cols, domain = domain, na.color = "transparent")
    pal_leg_fn <- colorNumeric(rev(mako_cols), domain = domain, reverse = FALSE)

  } else {
    # ── Count: turbo (warm rainbow) ───────────────────────────────────────
    pos_vals <- all_vals[is.finite(all_vals) & all_vals > 0]
    if (length(pos_vals) == 0) pos_vals <- c(0, 1)
    r <- range(pos_vals, na.rm = TRUE)
    if (r[1] == r[2]) r <- c(r[1] - 1, r[2] + 1)
    domain <- r

    turbo_cols <- viridisLite::turbo(100, begin = 0.1, end = 0.9)
    pal_fn     <- colorNumeric(turbo_cols, domain = domain, na.color = "transparent")
    pal_leg_fn <- colorNumeric(rev(turbo_cols), domain = domain, reverse = FALSE)
  }

  list(pal_fn = pal_fn, pal_leg_fn = pal_leg_fn,
       domain = domain, pos_vals = pos_vals)
}

# ─────────────────────────────────────────────────────────────────────────────
# LOAD MASTER BIRD RANGES
# ─────────────────────────────────────────────────────────────────────────────
master_bird_ranges <- arrow::read_parquet(
  "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/master_bird_ranges_3473.parquet"
) |> data.table::setDT()

master_bird_ranges <- master_bird_ranges |>
  dplyr::mutate(
    iucn = category,
    iucn_group = dplyr::case_when(
      category %in% c("CR", "EN", "VU") ~ "Threatened",
      category %in% c("NT")             ~ "Near Threatened",
      category %in% c("LC")             ~ "Least Concern",
      category %in% c("DD")             ~ "Data Deficient",
      category %in% c("NE")             ~ "Not Evaluated",
      TRUE                              ~ "Unknown"
    )
  ) |>
  filter(origin == 1, presence == 1, seasonal <= 3)

gc()
message(sprintf("1. master_bird_ranges: %.1fs", (proc.time()-t0)["elapsed"]))
# ─────────────────────────────────────────────────────────────────────────────
# LOAD OCCURRENCE DATA
# ─────────────────────────────────────────────────────────────────────────────
BIRD_occur <- arrow::read_parquet(
  "Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_AOI.parquet"
) |> data.table::setDT()|>
  dplyr::mutate(
    sci_name         = scientific_name,
    range_area_km2   = NA_real_
  )

gc()
message(sprintf("2. BIRD_occur: %.1fs", (proc.time()-t0)["elapsed"]))



bird_data_sources <- list(range = master_bird_ranges, occ = BIRD_occur)

# ─────────────────────────────────────────────────────────────────────────────
# SPATIAL LAYER LOADER
# ─────────────────────────────────────────────────────────────────────────────
load_layer <- function(path, dtolerance = 0) {
  lyr <- st_read(path, quiet = TRUE) |>
    clean_names() |> st_zm(drop = TRUE) |> st_make_valid()
  lyr <- lyr[!st_is_empty(lyr), ]
  lyr |>
    st_transform(3857) |>
    st_simplify(dTolerance = dtolerance) |>
    st_transform(4326)
}

# ─────────────────────────────────────────────────────────────────────────────
# LOAD ALL SPATIAL LAYERS
# ─────────────────────────────────────────────────────────────────────────────
# NEW - fast RDS loading:
message("Loading spatial layers from RDS cache...\n")
countries_sf   <- readRDS("Data/RDS/countries_sf.rds") |>
  mutate(country = normalize_names(country), pais = normalize_names(pais))

pa_sf          <- readRDS("Data/RDS/pa_sf.rds") |>
  mutate(nombre_1 = normalize_names(nombre_1), pais = normalize_names(pais))

programs_sf    <- readRDS("Data/RDS/programs_sf.rds") |>
  mutate(nombre = normalize_names(nombre), pais = normalize_names(pais))

potenciales_sf <- readRDS("Data/RDS/potenciales_sf.rds") |>
  mutate(nombre = normalize_names(nombre), pais = normalize_names(pais))

wdpa_sf        <- readRDS("Data/RDS/wdpa_sf.rds") |>
  mutate(name = normalize_names(name), pais = normalize_names(pais))

kba_sf         <- readRDS("Data/RDS/kba_sf.rds") |>
  mutate(nat_name = normalize_names(nat_name), pais = normalize_names(country))

wdpa_display_sf <- readRDS("Data/RDS/wdpa_display_sf.rds")
wdpa_display_sf$ca_id <- seq_len(nrow(wdpa_display_sf))

# Reassign IDs
countries_sf$ca_id   <- seq_len(nrow(countries_sf))
pa_sf$ca_id          <- seq_len(nrow(pa_sf))
programs_sf$ca_id    <- seq_len(nrow(programs_sf))
potenciales_sf$ca_id <- seq_len(nrow(potenciales_sf))
wdpa_sf$ca_id        <- seq_len(nrow(wdpa_sf))
kba_sf$ca_id         <- seq_len(nrow(kba_sf))
message("All spatial layers loaded!\n")

gc()

message(sprintf("3. Spatial layers: %.1fs\n", (proc.time()-t0)["elapsed"]))  # ← AFTER all layers




# After switching POINTS_MULTI to use ca_id, the bird data already has
# ca_id as poly_id. We just need a ca_id → name lookup for display.

build_ca_name_lookup <- function() {
  layers_to_join <- list(
    country     = list(sf = countries_sf,   name_col = "country"),
    pa          = list(sf = pa_sf,          name_col = "nombre_1"),
    programs    = list(sf = programs_sf,    name_col = "nombre"),
    potenciales = list(sf = potenciales_sf, name_col = "nombre"),
    wdpa        = list(sf = wdpa_sf,        name_col = "name"),
    kba         = list(sf = kba_sf,         name_col = "nat_name")
  )
  
  do.call(rbind, lapply(names(layers_to_join), function(lid) {
    cfg <- layers_to_join[[lid]]
    sf::st_drop_geometry(cfg$sf)[, c("ca_id", cfg$name_col, "pais")] |>
      setNames(c("ca_id", "poly_name", "pais")) |>
      dplyr::mutate(layer = lid,
                    poly_name = normalize_names(poly_name))
  }))
}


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
       poly_col = "name",     name_col = "name"),
  list(id = "kba", label = "Key Biodiversity Areas", sf = kba_sf,
       poly_col = "nat_name", name_col = "nat_name")
)

LAYER_IDS    <- sapply(LAYER_CONFIG, `[[`, "id")
LAYER_LABELS <- setNames(sapply(LAYER_CONFIG, `[[`, "label"), LAYER_IDS)

get_layer_cfg <- function(layer_id) {
  LAYER_CONFIG[sapply(LAYER_CONFIG, `[[`, "id") == layer_id][[1]]
}
get_layer_sf <- function(layer_id) get_layer_cfg(layer_id)$sf

# ─────────────────────────────────────────────────────────────────────────────
# PRE-COMPUTE WDPA STATS + POLYGON-LEVEL METRICS
# ─────────────────────────────────────────────────────────────────────────────
compute_wdpa_stats <- function(bird_df) {
  wdpa_rows <- bird_df |> dplyr::filter(layer == "wdpa")
  wdpa_rows |>
    dplyr::group_by(poly_id) |>
    dplyr::summarise(
      poly_name              = data.table::first(poly_name),
      richness           = dplyr::n_distinct(sci_name, na.rm = TRUE),
      threatened         = dplyr::n_distinct(sci_name[iucn_group == "Threatened"], na.rm = TRUE),
      threat_score = sum(dplyr::case_when(
        iucn_group == "Threatened" & iucn == "CR" ~ 4L,
        iucn_group == "Threatened" & iucn == "EN" ~ 3L,
        iucn_group == "Threatened" & iucn == "VU" ~ 2L,
        TRUE ~ 0L
      ), na.rm = TRUE),
      pct_threatened = round(dplyr::n_distinct(sci_name[iucn_group == "Threatened"], na.rm = TRUE) /
                               max(dplyr::n_distinct(sci_name, na.rm = TRUE), 1) * 100, 1),
      endemic            = dplyr::n_distinct(sci_name[!is.na(endemic) & endemic], na.rm = TRUE),
      weighted_endemism = sum(1 / range_area_km2[range_area_km2 > 0], na.rm = TRUE),
      richness_per_km2   = dplyr::first(richness_per_km2),
      biodiv_surplus_std = dplyr::first(biodiv_surplus_std),
      .groups = "drop"
    )
}

wdpa_stats_range <- compute_wdpa_stats(master_bird_ranges)
wdpa_stats_occ   <- compute_wdpa_stats(BIRD_occur)

# ─────────────────────────────────────────────────────────────────────────────
# SHARED WDPA OVERLAY
# ─────────────────────────────────────────────────────────────────────────────
WDPA_LABEL_STYLE <- list(
  "background-color" = "rgba(13, 27, 42, 0.85)",
  "color"            = "#e0e0e0",
  "border-color"     = "rgba(79, 195, 247, 0.3)",
  "border-radius"    = "4px",
  "font-size"        = "12px"
)

add_wdpa_layer <- function(map_or_proxy, wdpa_joined, country_filter = "all") {
  overlay <- wdpa_joined
  if (country_filter != "all" && "pais" %in% names(overlay))
    overlay <- overlay |> dplyr::filter(pais == country_filter)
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

prepare_wdpa_overlay <- function(wdpa_stats_df, stat_col, label_text) {
  wdpa_display_sf |>
    dplyr::left_join(
      wdpa_stats_df |> dplyr::select(poly_id, stat_value = !!rlang::sym(stat_col)),
      by = c("ca_id" = "poly_id"),
      relationship = "many-to-one"
    ) |>
    dplyr::mutate(
      stat_value = tidyr::replace_na(stat_value, 0),
      stat_label = label_text
    )
}

# Prepare WDPA for a richness index selection (richness tab only)
prepare_wdpa_for_ri <- function(wdpa_stats_df, ri) {
  if (ri == "count") {
    return(prepare_wdpa_overlay(wdpa_stats_df, "richness", "spp"))
  }
  stat_lbl <- RICHNESS_INDEX_SHORT[[ri]]
  
  if (ri == "log_richness_km2") {
    return(
      wdpa_display_sf |>
        dplyr::left_join(
          wdpa_stats_df |> dplyr::select(poly_id, richness_per_km2),
          by = c("ca_id" = "poly_id"),
          relationship = "many-to-one"
        ) |>
        dplyr::mutate(
          richness_per_km2 = tidyr::replace_na(richness_per_km2, 0),
          stat_value = round(log1p(richness_per_km2), 2),
          stat_label = stat_lbl
        )
    )
  }
  
  wdpa_display_sf |>
    dplyr::left_join(
      wdpa_stats_df |> dplyr::select(poly_id, stat_value = !!rlang::sym(ri)),
      by = c("ca_id" = "poly_id"),
      relationship = "many-to-one"
    ) |>
    dplyr::mutate(
      stat_value = round(tidyr::replace_na(stat_value, 0), 2),
      stat_label = stat_lbl
    )
}

cat("Pre-computing WDPA overlays...\n")
WDPA_OVERLAY_RANGE <- list(
  count              = prepare_wdpa_overlay(wdpa_stats_range, "richness",      "spp"),
  log_richness_km2   = prepare_wdpa_for_ri( wdpa_stats_range, "log_richness_km2"),
  biodiv_surplus_std = prepare_wdpa_for_ri( wdpa_stats_range, "biodiv_surplus_std"),
  threatened         = prepare_wdpa_overlay(wdpa_stats_range, "threatened",    "threatened spp"),
  threat_score       = prepare_wdpa_overlay(wdpa_stats_range, "threat_score",  "threat score"),
  pct_threatened     = prepare_wdpa_overlay(wdpa_stats_range, "pct_threatened","% threatened")
)
WDPA_OVERLAY_OCC <- list(
  count              = prepare_wdpa_overlay(wdpa_stats_occ, "richness",      "spp"),
  log_richness_km2   = prepare_wdpa_for_ri( wdpa_stats_occ, "log_richness_km2"),
  biodiv_surplus_std = prepare_wdpa_for_ri( wdpa_stats_occ, "biodiv_surplus_std"),
  threatened         = prepare_wdpa_overlay(wdpa_stats_occ, "threatened",    "threatened spp"),
  threat_score       = prepare_wdpa_overlay(wdpa_stats_occ, "threat_score",  "threat score"),
  pct_threatened     = prepare_wdpa_overlay(wdpa_stats_occ, "pct_threatened","% threatened")
)
message(sprintf("9. WDPA overlays: %.1fs", (proc.time()-t0)["elapsed"]))

# ─────────────────────────────────────────────────────────────────────────────
# HELPER: filter master intersection table
# ─────────────────────────────────────────────────────────────────────────────
filter_ranges <- function(df, layer_id = "pa", range_filter = "all",
                          endemic_only = FALSE, iucn_sel = "All") {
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
# SHARED HELPERS
# ─────────────────────────────────────────────────────────────────────────────
SMALL_WORDS_ES <- c("de", "del", "la", "las", "los", "el", "y", "e", "a",
                     "en", "por", "para", "con", "sin", "al", "un", "una")

title_case_es <- function(x) {
  words <- strsplit(x, " ")[[1]]
  words <- purrr::imap_chr(words, function(w, i) {
    if (i == 1 || !tolower(w) %in% SMALL_WORDS_ES)
      paste0(toupper(substr(w, 1, 1)), tolower(substr(w, 2, nchar(w))))
    else tolower(w)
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

# ─────────────────────────────────────────────────────────────────────────────
# PRE-COMPUTE ALL MAP STATS AT STARTUP
# ─────────────────────────────────────────────────────────────────────────────
message("Pre-computing map stats...\n")

precompute_stats <- function(bird_df, layer_id) {
  # Convert to data.table for speed
  dt <- data.table::as.data.table(bird_df)
  dt <- dt[layer == layer_id]
  
  dt[, .(
    poly_name              = data.table::first(poly_name),
    count              = data.table::uniqueN(sci_name),
    endemic_spp        = data.table::uniqueN(sci_name[!is.na(endemic) & endemic]),
    weighted_endemism = sum(1 / range_area_km2[range_area_km2 > 0], na.rm = TRUE),
    rr_spp             = data.table::uniqueN(sci_name[!is.na(range_area_km2) &
                                                        range_area_km2 < 50000]),
    threatened_spp     = data.table::uniqueN(sci_name[iucn_group == "Threatened"]),
    threatened         = data.table::uniqueN(sci_name[iucn_group == "Threatened"]),
    threat_score       = sum(fcase(
      iucn == "CR", 4L,
      iucn == "EN", 3L,
      iucn == "VU", 2L,
      default = 0L), na.rm = TRUE),
    pct_threatened     = round(
      data.table::uniqueN(sci_name[iucn_group == "Threatened"]) /
        max(data.table::uniqueN(sci_name), 1) * 100, 1),
    richness_per_km2   = data.table::first(richness_per_km2),
    log_richness_km2   = log1p(data.table::first(richness_per_km2)),
    biodiv_surplus_std = data.table::first(biodiv_surplus_std)
  ), by = poly_id][!is.na(poly_id) & poly_id != ""]
}

LAYER_IDS_DATA <- c("country","pa","programs","potenciales","wdpa","kba")

MAP_STATS_RANGE <- setNames(
  lapply(LAYER_IDS_DATA, function(lid)
    precompute_stats(master_bird_ranges, lid)),
  LAYER_IDS_DATA
)

MAP_STATS_OCC <- setNames(
  lapply(LAYER_IDS_DATA, function(lid)
    precompute_stats(BIRD_occur, lid)),
  LAYER_IDS_DATA
)

#_______________________________________________________________________
#________________________________________________________________________

library(dplyr)
library(openxlsx)

# ── Helper: collapse species ─────────────────────────────────────
collapse_species <- function(df) {
  df |>
    distinct(layer, poly_id, poly_name,pais, sci_name, .keep_all = TRUE) |>
    group_by(layer, poly_id, poly_name,pais) |>
    summarise(
      n_species    = n_distinct(sci_name),
      n_threatened = n_distinct(sci_name[iucn_group == "Threatened"]),
      n_endemic    = n_distinct(sci_name[!is.na(endemic) & endemic]),
      n_migratory  = n_distinct(sci_name[migration %in% 
                                           c("Full Migrant", "Altitudinal Migrant", "Nomadic")]),
      threatened_list = paste(sort(unique(sci_name[iucn_group == "Threatened"])), collapse = ", "),
      endemic_list    = paste(sort(unique(sci_name[!is.na(endemic) & endemic])), collapse = ", "),
      # migratory_list intentionally dropped to reduce size
      .groups = "drop"
    ) |>
    arrange(layer, poly_id)
}

# ── Process data ────────────────────────────────────────────────
cat("Processing species...\n")

spp_r <- collapse_species(master_bird_ranges)
spp_o <- collapse_species(BIRD_occur)

bind_map_stats <- function(map_stats) {
  
  bind_rows(lapply(names(map_stats), function(layer_name) {
    
    df <- map_stats[[layer_name]]
    
    # Only keep elements that are data.frames/data.tables
    if (!is.data.frame(df)) return(NULL)
    
    df |> mutate(layer = layer_name)
    
  }))
}

map_occ   <- bind_map_stats(MAP_STATS_OCC)
map_range <- bind_map_stats(MAP_STATS_RANGE)


spp_o_full <- spp_o |>
  left_join(map_occ, by = c("layer", "poly_id", "poly_name"))

spp_r_full <- spp_r |>
  left_join(map_range, by = c("layer", "poly_id", "poly_name"))


#write_by_layer(spp_r_full, "NCI_species_ranges2")
#write_by_layer(spp_o_full, "NCI_species_occ2")


#_______________________________________________________________________
#________________________________________________________________________

gc()
message("Map stats pre-computed!\n")

message(sprintf("4. Stats pre-compute: %.1fs\n", (proc.time()-t0)["elapsed"]))  # ← AFTER stats


# ─────────────────────────────────────────────────────────────────────────────
# PRE-JOIN SPATIAL + STATS — ready-to-render sf objects
# Eliminates spatial joins on every user interaction
# ─────────────────────────────────────────────────────────────────────────────
message("Pre-joining spatial layers with stats...\n")

# Helper: join stats onto sf object and fill NAs
join_stats_to_sf <- function(sf_obj, stats_df, name_col) {
  stats_df <- as.data.frame(stats_df)
  sf_obj |>
    dplyr::left_join(
      stats_df,
      by = c("ca_id" = "poly_id"),
      relationship = "many-to-one"
    ) |>
    dplyr::mutate(
      pa_name            = .data[[name_col]],
      count              = tidyr::replace_na(count, 0L),
      endemic_spp        = tidyr::replace_na(endemic_spp, 0L),
      rr_spp             = tidyr::replace_na(rr_spp, 0L),
      threatened_spp     = tidyr::replace_na(threatened_spp, 0L),
      threatened         = tidyr::replace_na(threatened, 0L),
      threat_score       = tidyr::replace_na(threat_score, 0L),
      pct_threatened     = tidyr::replace_na(pct_threatened, 0),
      richness_per_km2   = tidyr::replace_na(richness_per_km2, 0),
      log_richness_km2   = tidyr::replace_na(log_richness_km2, 0),
      biodiv_surplus_std = tidyr::replace_na(biodiv_surplus_std, 0)
    )
}

# Layer definitions: id, sf object, name column
LAYER_SF_MAP <- list(
  country     = list(sf = countries_sf,   name_col = "country"),
  pa          = list(sf = pa_sf,          name_col = "nombre_1"),
  programs    = list(sf = programs_sf,    name_col = "nombre"),
  potenciales = list(sf = potenciales_sf, name_col = "nombre"),
  wdpa        = list(sf = wdpa_sf,        name_col = "name"),
  kba         = list(sf = kba_sf,         name_col = "nat_name")
)

# Build all 12 combinations (6 layers x 2 sources)
PRE_MAP_RANGE <- setNames(
  lapply(LAYER_IDS_DATA, function(lid) {
    cfg <- LAYER_SF_MAP[[lid]]
    join_stats_to_sf(cfg$sf, MAP_STATS_RANGE[[lid]], cfg$name_col)
  }),
  LAYER_IDS_DATA
)

# DEBUG — check wdpa join result
tmp <- PRE_MAP_RANGE$wdpa
message(sprintf("PRE_MAP_RANGE wdpa: rows=%d cols=%d has_count=%s has_pa_name=%s count_gt0=%d",
                nrow(tmp), ncol(tmp),
                "count" %in% names(tmp),
                "pa_name" %in% names(tmp),
                sum(tmp$count > 0, na.rm=TRUE)
))
rm(tmp)

PRE_MAP_OCC <- setNames(
  lapply(LAYER_IDS_DATA, function(lid) {
    cfg <- LAYER_SF_MAP[[lid]]
    join_stats_to_sf(cfg$sf, MAP_STATS_OCC[[lid]], cfg$name_col)
  }),
  LAYER_IDS_DATA
)

gc()
message("All spatial joins pre-computed!\n")

# ── Pre-compute centroids for visible_polys ───────────────────────────────
cat("Pre-computing centroids...\n")

add_centroids <- function(pre_map_list) {
  setNames(lapply(names(pre_map_list), function(lid) {
    md <- pre_map_list[[lid]]
    cents <- if (lid == "wdpa") {
      suppressWarnings(sf::st_point_on_surface(md))
    } else {
      suppressWarnings(sf::st_centroid(md))
    }
    coords <- sf::st_coordinates(cents)
    result <- md |>
      sf::st_drop_geometry() |>
      dplyr::mutate(lng = coords[, 1], lat = coords[, 2])
    
    # DEBUG
    message(sprintf("add_centroids [%s]: rows=%d has_count=%s count_gt0=%d",
                    lid, nrow(result),
                    "count" %in% names(result),
                    sum(result$count > 0, na.rm=TRUE)))
    result
  }), names(pre_map_list))
}

PRE_CENTROIDS_RANGE <- add_centroids(PRE_MAP_RANGE)
PRE_CENTROIDS_OCC   <- add_centroids(PRE_MAP_OCC)
gc()
message(sprintf("8. Centroids: %.1fs", (proc.time()-t0)["elapsed"]))


# ── Layer-level species totals (for value boxes) ──────────────────────────
message("Pre-computing layer totals...\n")

precompute_layer_totals <- function(bird_df) {
  setNames(
    lapply(LAYER_IDS_DATA, function(lid) {
      df <- bird_df |> dplyr::filter(layer == lid)
      
      # Total by country for country filter
      country_totals <- df |>
        dplyr::group_by(pais) |>
        dplyr::summarise(
          total_species   = dplyr::n_distinct(sci_name),
          total_threatened = dplyr::n_distinct(
            sci_name[iucn_group == "Threatened"]),
          .groups = "drop"
        )
      
      # Grand total
      grand_total <- dplyr::tibble(
        pais             = "all",
        total_species    = dplyr::n_distinct(df$sci_name),
        total_threatened = dplyr::n_distinct(
          df$sci_name[df$iucn_group == "Threatened"])
      )
      
      dplyr::bind_rows(grand_total, country_totals)
    }),
    LAYER_IDS_DATA
  )
}

LAYER_TOTALS_RANGE <- precompute_layer_totals(master_bird_ranges)
LAYER_TOTALS_OCC   <- precompute_layer_totals(BIRD_occur)
gc()
message("Layer totals pre-computed!\n")

message(sprintf("6. Layer totals: %.1fs\n", (proc.time()-t0)["elapsed"]))


message(sprintf("=== TOTAL STARTUP: %.1fs ===\n", (proc.time()-t0)["elapsed"]))


# ── Pre-compute species-level data for IUCN charts ────────────────────────
cat("Pre-computing species level data...\n")

precompute_spp_level <- function(bird_df, layer_id) {
  bird_df |>
    dplyr::filter(layer == layer_id) |>
    dplyr::distinct(sci_name, .keep_all = TRUE)
}

SPP_LEVEL_RANGE <- setNames(
  lapply(LAYER_IDS_DATA, function(lid)
    precompute_spp_level(master_bird_ranges, lid)),
  LAYER_IDS_DATA
)

SPP_LEVEL_OCC <- setNames(
  lapply(LAYER_IDS_DATA, function(lid)
    precompute_spp_level(BIRD_occur, lid)),
  LAYER_IDS_DATA
)

gc()
message(sprintf("7. SPP level: %.1fs", (proc.time()-t0)["elapsed"]))