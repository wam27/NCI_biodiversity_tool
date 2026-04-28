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
library(arrow)

t0 <- proc.time()
message("=== STARTUP TIMING ===\n")

options(shiny.maxRequestSize = 100 * 1024^2)
sf::sf_use_s2(FALSE)

# ─────────────────────────────────────────────────────────────────────────────
# HELPERS
# ─────────────────────────────────────────────────────────────────────────────
normalize_names <- function(x) {
  stringi::stri_trans_general(as.character(x), "Latin-ASCII") |> trimws()
}

SMALL_WORDS_ES <- c("de","del","la","las","los","el","y","e","a",
                    "en","por","para","con","sin","al","un","una")

title_case_es <- function(x) {
  words <- strsplit(x, " ")[[1]]
  words <- purrr::imap_chr(words, function(w, i) {
    if (i == 1 || !tolower(w) %in% SMALL_WORDS_ES)
      paste0(toupper(substr(w,1,1)), tolower(substr(w,2,nchar(w))))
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
# LOAD METRICS TABLES
# These are the pre-computed polygon-level metric tables produced by the
# offline preprocessing pipeline (preprocessing_pipeline.R).
# One row per polygon x layer. No species-level rows.
# ─────────────────────────────────────────────────────────────────────────────
metrics     <- arrow::read_parquet(
  "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/master_bird_ranges_3473_v2.parquet"
) |> data.table::setDT()

occ_metrics <- arrow::read_parquet(
  "Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_AOI_v2.parquet"
) |> data.table::setDT()

message(sprintf("1. Metrics loaded — ranges: %d rows, occ: %d rows  %.1fs",
                nrow(metrics), nrow(occ_metrics),
                (proc.time()-t0)["elapsed"]))

# ─────────────────────────────────────────────────────────────────────────────
# LOAD SLIM SPECIES TABLES
# One row per species. Used for IUCN charts and species-level lookups.
# Replaces master_bird_ranges and BIRD_occur for species-level queries.
# ─────────────────────────────────────────────────────────────────────────────
spp_slim     <- arrow::read_parquet(
  "Data/Lists/List of Birds/spp_slim.parquet"
)

occ_spp_slim <- arrow::read_parquet(
  "Data/Occurrences/eBird/eBird_AOI/occ_spp_slim.parquet"
)

message(sprintf("2. Species slim tables — ranges: %d spp, occ: %d spp  %.1fs",
                nrow(spp_slim), nrow(occ_spp_slim),
                (proc.time()-t0)["elapsed"]))

gc()

# ─────────────────────────────────────────────────────────────────────────────
# LOAD SPATIAL LAYERS
# ─────────────────────────────────────────────────────────────────────────────
message("Loading spatial layers from RDS cache...\n")

countries_sf   <- readRDS("Data/RDS/countries_sf.rds")
pa_sf          <- readRDS("Data/RDS/pa_sf.rds")
programs_sf    <- readRDS("Data/RDS/programs_sf.rds")
potenciales_sf <- readRDS("Data/RDS/potenciales_sf.rds")
wdpa_sf        <- readRDS("Data/RDS/wdpa_sf.rds")
kba_sf         <- readRDS("Data/RDS/kba_sf.rds")
wdpa_display_sf <- readRDS("Data/RDS/wdpa_display_sf.rds")

message(sprintf("3. Spatial layers loaded  %.1fs", (proc.time()-t0)["elapsed"]))
gc()

# ─────────────────────────────────────────────────────────────────────────────
# LAYER CONFIG
# ─────────────────────────────────────────────────────────────────────────────
LAYER_IDS_DATA <- c("country","pa","programs","potenciales","wdpa","kba")

LAYER_CONFIG <- list(
  list(id = "country",     label = "Countries",             sf = countries_sf),
  list(id = "pa",          label = "Protected Areas (NCI)", sf = pa_sf),
  list(id = "programs",    label = "Programs",              sf = programs_sf),
  list(id = "potenciales", label = "Projected 2030",        sf = potenciales_sf),
  list(id = "wdpa",        label = "WDPA",                  sf = wdpa_sf),
  list(id = "kba",         label = "Key Biodiversity Areas",sf = kba_sf)
)

LAYER_IDS    <- sapply(LAYER_CONFIG, `[[`, "id")
LAYER_LABELS <- setNames(sapply(LAYER_CONFIG, `[[`, "label"), LAYER_IDS)

get_layer_cfg <- function(layer_id)
  LAYER_CONFIG[sapply(LAYER_CONFIG, `[[`, "id") == layer_id][[1]]

get_layer_sf <- function(layer_id) get_layer_cfg(layer_id)$sf

# ─────────────────────────────────────────────────────────────────────────────
# RANGE SIZE CONFIG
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
# RICHNESS INDEX CONFIG
# ─────────────────────────────────────────────────────────────────────────────
RICHNESS_INDEX_CHOICES <- c(
  "Species count"       = "richness",
  "Richness / km\u00B2" = "log_richness_km2",
  "Conservation value"  = "biodiv_surplus_std"
)

RICHNESS_INDEX_LABELS <- c(
  richness           = "Species count",
  log_richness_km2   = "Richness / km\u00B2",
  biodiv_surplus_std = "Conservation value"
)

RICHNESS_INDEX_SHORT <- c(
  richness           = "spp",
  log_richness_km2   = "spp/km\u00B2",
  biodiv_surplus_std = "Conservation value"
)

DIVERGING_INDICES    <- c("biodiv_surplus_std")
LOG_DENSITY_INDICES  <- c("log_richness_km2")

format_ri <- function(val, ri) {
  if (ri == "richness") return(format(round(val), big.mark = ","))
  round(val, 2)
}

# ─────────────────────────────────────────────────────────────────────────────
# PALETTE HELPER
# ─────────────────────────────────────────────────────────────────────────────
make_palette <- function(all_vals, ri) {
  is_div     <- ri %in% DIVERGING_INDICES
  is_log_den <- ri %in% LOG_DENSITY_INDICES

  if (is_div) {
    ok      <- all_vals[is.finite(all_vals)]
    if (length(ok) == 0) ok <- c(-1, 1)
    abs_max <- max(abs(ok), na.rm = TRUE)
    if (abs_max == 0) abs_max <- 1
    domain  <- c(-abs_max, abs_max)
    div_cols <- c("#2166ac","#67a9cf","#d1e5f0","#f7f7f7","#fddbc7","#ef8a62","#b2182b")
    pal_fn     <- colorNumeric(div_cols,       domain = domain, na.color = "transparent")
    pal_leg_fn <- colorNumeric(rev(div_cols),  domain = domain, reverse = FALSE)
    pos_vals   <- ok

  } else if (is_log_den) {
    pos_vals <- all_vals[is.finite(all_vals) & all_vals > 0]
    if (length(pos_vals) == 0) pos_vals <- c(0, 1)
    r <- range(pos_vals, na.rm = TRUE)
    if (r[1] == r[2]) r <- c(r[1]-1, r[2]+1)
    domain     <- r
    mako_cols  <- viridisLite::mako(100, begin = 0.1, end = 0.9)
    pal_fn     <- colorNumeric(mako_cols,      domain = domain, na.color = "transparent")
    pal_leg_fn <- colorNumeric(rev(mako_cols), domain = domain, reverse = FALSE)

  } else {
    pos_vals <- all_vals[is.finite(all_vals) & all_vals > 0]
    if (length(pos_vals) == 0) pos_vals <- c(0, 1)
    r <- range(pos_vals, na.rm = TRUE)
    if (r[1] == r[2]) r <- c(r[1]-1, r[2]+1)
    domain      <- r
    turbo_cols  <- viridisLite::turbo(100, begin = 0.1, end = 0.9)
    pal_fn      <- colorNumeric(turbo_cols,      domain = domain, na.color = "transparent")
    pal_leg_fn  <- colorNumeric(rev(turbo_cols), domain = domain, reverse = FALSE)
  }

  list(pal_fn = pal_fn, pal_leg_fn = pal_leg_fn,
       domain = domain, pos_vals = pos_vals)
}

# ─────────────────────────────────────────────────────────────────────────────
# BUILD MAP STATS FROM METRICS TABLES
# Replaces precompute_stats — metrics are already computed, just reshape.
# One entry per layer: a data.frame with area_code + all metric columns.
# ─────────────────────────────────────────────────────────────────────────────
build_map_stats <- function(metrics_dt) {
  setNames(
    lapply(LAYER_IDS_DATA, function(lid) {
      metrics_dt[layer == lid] |>
        as.data.frame() |>
        dplyr::mutate(
          log_richness_km2 = log1p(richness_per_km2),
          # pa_name for display — norm_name is the canonical display column
          pa_name = norm_name
        )
    }),
    LAYER_IDS_DATA
  )
}

MAP_STATS_RANGE <- build_map_stats(metrics)
MAP_STATS_OCC   <- build_map_stats(occ_metrics)

message(sprintf("4. Map stats built  %.1fs", (proc.time()-t0)["elapsed"]))

# ─────────────────────────────────────────────────────────────────────────────
# PRE-JOIN SPATIAL + STATS
# Join metrics onto sf objects once at startup.
# Modules use these directly — no per-user spatial joins.
# ─────────────────────────────────────────────────────────────────────────────
join_stats_to_sf <- function(sf_obj, stats_df) {
  sf_obj |>
    dplyr::left_join(
      as.data.frame(stats_df),
      by       = "area_code",
      relationship = "many-to-one"
    ) |>
    dplyr::mutate(
      pa_name            = dplyr::coalesce(norm_name.y, norm_name.x, area_code),
      richness           = tidyr::replace_na(richness,           0L),
      n_threatened       = tidyr::replace_na(n_threatened,       0L),
      n_endemic          = tidyr::replace_na(n_endemic,          0L),
      n_range_restricted = tidyr::replace_na(n_range_restricted, 0L),
      threat_score       = tidyr::replace_na(threat_score,       0L),
      pct_threatened     = tidyr::replace_na(pct_threatened,     0),
      richness_per_km2   = tidyr::replace_na(richness_per_km2,   0),
      log_richness_km2   = tidyr::replace_na(log_richness_km2,   0),
      biodiv_surplus_std = tidyr::replace_na(biodiv_surplus_std, 0),
      range_rarity       = tidyr::replace_na(range_rarity,       0),
      cri                = tidyr::replace_na(cri,                NA_real_)
    )
}

LAYER_SF_MAP <- list(
  country     = countries_sf,
  pa          = pa_sf,
  programs    = programs_sf,
  potenciales = potenciales_sf,
  wdpa        = wdpa_sf,
  kba         = kba_sf
)

PRE_MAP_RANGE <- setNames(
  lapply(LAYER_IDS_DATA, function(lid)
    join_stats_to_sf(LAYER_SF_MAP[[lid]], MAP_STATS_RANGE[[lid]])),
  LAYER_IDS_DATA
)

PRE_MAP_OCC <- setNames(
  lapply(LAYER_IDS_DATA, function(lid)
    join_stats_to_sf(LAYER_SF_MAP[[lid]], MAP_STATS_OCC[[lid]])),
  LAYER_IDS_DATA
)

message(sprintf("5. Spatial joins done  %.1fs", (proc.time()-t0)["elapsed"]))
gc()

# ─────────────────────────────────────────────────────────────────────────────
# PRE-COMPUTE CENTROIDS
# ─────────────────────────────────────────────────────────────────────────────
add_centroids <- function(pre_map_list) {
  setNames(lapply(names(pre_map_list), function(lid) {
    md    <- pre_map_list[[lid]]
    cents <- if (lid == "wdpa")
      suppressWarnings(sf::st_point_on_surface(md))
    else
      suppressWarnings(sf::st_centroid(md))
    coords <- sf::st_coordinates(cents)
    md |>
      sf::st_drop_geometry() |>
      dplyr::mutate(lng = coords[, 1], lat = coords[, 2])
  }), names(pre_map_list))
}

PRE_CENTROIDS_RANGE <- add_centroids(PRE_MAP_RANGE)
PRE_CENTROIDS_OCC   <- add_centroids(PRE_MAP_OCC)

message(sprintf("6. Centroids done  %.1fs", (proc.time()-t0)["elapsed"]))
gc()

# ─────────────────────────────────────────────────────────────────────────────
# SPECIES-LEVEL DATA FOR IUCN CHARTS
# Built from spp_slim + spp_list in metrics.
# One entry per layer: distinct species present in that layer.
# ─────────────────────────────────────────────────────────────────────────────
build_spp_level <- function(metrics_dt, spp_slim_df) {
  setNames(
    lapply(LAYER_IDS_DATA, function(lid) {
      
      # Get unique species per country from metrics
      # spp_list is per polygon — join pais from the metrics row
      spp_with_country <- metrics_dt[layer == lid, .(pais, spp_list)] |>
        as.data.frame() |>
        dplyr::mutate(sci_name = strsplit(spp_list, "; ")) |>
        tidyr::unnest(sci_name) |>
        dplyr::select(pais, sci_name) |>
        dplyr::distinct()
      
      # Join species attributes
      spp_with_country |>
        dplyr::left_join(
          spp_slim_df |>
            dplyr::rename(iucn = category) |>
            dplyr::mutate(
              iucn_group = dplyr::case_when(
                iucn %in% c("CR","EN","VU") ~ "Threatened",
                iucn == "NT"                ~ "Near Threatened",
                iucn == "LC"                ~ "Least Concern",
                iucn == "DD"                ~ "Data Deficient",
                TRUE                        ~ "Unknown"
              )
            ),
          by = "sci_name"
        )
    }),
    LAYER_IDS_DATA
  )
}

SPP_LEVEL_RANGE <- build_spp_level(metrics,     spp_slim)
SPP_LEVEL_OCC   <- build_spp_level(occ_metrics, occ_spp_slim)

message(sprintf("7. Species level done  %.1fs", (proc.time()-t0)["elapsed"]))
gc()

# ─────────────────────────────────────────────────────────────────────────────
# LAYER TOTALS (for value boxes)
# ─────────────────────────────────────────────────────────────────────────────
# ─────────────────────────────────────────────────────────────────────────────
# LAYER TOTALS — unique species per layer (for value boxes)
# Uses SPP_LEVEL tables which already contain one row per unique species.
# ─────────────────────────────────────────────────────────────────────────────
precompute_layer_totals <- function(spp_level_list) {
  setNames(
    lapply(LAYER_IDS_DATA, function(lid) {
      df <- spp_level_list[[lid]]
      
      # Grand total across all countries
      grand <- dplyr::tibble(
        pais             = "all",
        total_species    = dplyr::n_distinct(df$sci_name),
        total_threatened = dplyr::n_distinct(
          df$sci_name[df$iucn %in% c("CR","EN","VU")])
      )
      
      # Per-country totals — only if pais column exists
      if ("pais" %in% names(df)) {
        country <- df |>
          dplyr::group_by(pais) |>
          dplyr::summarise(
            total_species    = dplyr::n_distinct(sci_name),
            total_threatened = dplyr::n_distinct(
              sci_name[iucn %in% c("CR","EN","VU")]),
            .groups = "drop"
          )
        return(dplyr::bind_rows(grand, country))
      }
      
      grand
    }),
    LAYER_IDS_DATA
  )
}

LAYER_TOTALS_RANGE <- precompute_layer_totals(SPP_LEVEL_RANGE)
LAYER_TOTALS_OCC   <- precompute_layer_totals(SPP_LEVEL_OCC)

message(sprintf("8. Layer totals done  %.1fs", (proc.time()-t0)["elapsed"]))

# ─────────────────────────────────────────────────────────────────────────────
# WDPA OVERLAY
# ─────────────────────────────────────────────────────────────────────────────
WDPA_LABEL_STYLE <- list(
  "background-color" = "rgba(13,27,42,0.85)",
  "color"            = "#e0e0e0",
  "border-color"     = "rgba(79,195,247,0.3)",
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
      data        = overlay,
      group       = "wdpa_overlay",
      layerId     = paste0("wdpa_", overlay$area_code),
      fillColor   = "#444444",
      fillOpacity = 0.3,
      weight      = 0.5,
      color       = "#888888",
      label       = ~paste0(norm_name, " (WDPA) \u2014 ", stat_value, " ", stat_label),
      labelOptions = labelOptions(style = WDPA_LABEL_STYLE)
    )
}

prepare_wdpa_overlay <- function(wdpa_stats_df, stat_col, label_text) {
  wdpa_display_sf |>
    dplyr::left_join(
      wdpa_stats_df |> dplyr::select(area_code, stat_value = !!rlang::sym(stat_col)),
      by       = "area_code",
      relationship = "many-to-one"
    ) |>
    dplyr::mutate(
      stat_value = tidyr::replace_na(stat_value, 0),
      stat_label = label_text
    )
}

prepare_wdpa_for_ri <- function(wdpa_stats_df, ri) {
  stat_lbl <- RICHNESS_INDEX_SHORT[[ri]]

  if (ri == "richness")
    return(prepare_wdpa_overlay(wdpa_stats_df, "richness", "spp"))

  if (ri == "log_richness_km2") {
    return(
      wdpa_display_sf |>
        dplyr::left_join(
          wdpa_stats_df |> dplyr::select(area_code, richness_per_km2),
          by = "area_code", relationship = "many-to-one"
        ) |>
        dplyr::mutate(
          richness_per_km2 = tidyr::replace_na(richness_per_km2, 0),
          stat_value       = round(log1p(richness_per_km2), 2),
          stat_label       = stat_lbl
        )
    )
  }

  wdpa_display_sf |>
    dplyr::left_join(
      wdpa_stats_df |> dplyr::select(area_code, stat_value = !!rlang::sym(ri)),
      by = "area_code", relationship = "many-to-one"
    ) |>
    dplyr::mutate(
      stat_value = round(tidyr::replace_na(stat_value, 0), 2),
      stat_label = stat_lbl
    )
}

wdpa_range_stats <- as.data.frame(MAP_STATS_RANGE$wdpa)
wdpa_occ_stats   <- as.data.frame(MAP_STATS_OCC$wdpa)

WDPA_OVERLAY_RANGE <- list(
  richness           = prepare_wdpa_for_ri(  wdpa_range_stats, "richness"),
  log_richness_km2   = prepare_wdpa_for_ri(  wdpa_range_stats, "log_richness_km2"),
  biodiv_surplus_std = prepare_wdpa_for_ri(  wdpa_range_stats, "biodiv_surplus_std"),
  n_threatened       = prepare_wdpa_overlay( wdpa_range_stats, "n_threatened",   "threatened spp"),
  threat_score       = prepare_wdpa_overlay( wdpa_range_stats, "threat_score",   "threat score"),
  pct_threatened     = prepare_wdpa_overlay( wdpa_range_stats, "pct_threatened", "% threatened"),
  cri                = prepare_wdpa_overlay( wdpa_range_stats, "cri",            "CRI")
)

WDPA_OVERLAY_OCC <- list(
  richness           = prepare_wdpa_for_ri(  wdpa_occ_stats, "richness"),
  log_richness_km2   = prepare_wdpa_for_ri(  wdpa_occ_stats, "log_richness_km2"),
  biodiv_surplus_std = prepare_wdpa_for_ri(  wdpa_occ_stats, "biodiv_surplus_std"),
  n_threatened       = prepare_wdpa_overlay( wdpa_occ_stats, "n_threatened",   "threatened spp"),
  threat_score       = prepare_wdpa_overlay( wdpa_occ_stats, "threat_score",   "threat score"),
  pct_threatened     = prepare_wdpa_overlay( wdpa_occ_stats, "pct_threatened", "% threatened"),
  cri                = prepare_wdpa_overlay( wdpa_occ_stats, "cri",            "CRI")
)

message(sprintf("9. WDPA overlays done  %.1fs", (proc.time()-t0)["elapsed"]))
gc()

# ─────────────────────────────────────────────────────────────────────────────
# FILTER HELPER (for modules that filter by range size)
# range_area_km2 is only available for ranges, not occurrences
# ─────────────────────────────────────────────────────────────────────────────
filter_metrics <- function(df, layer_id = "pa", range_filter = "all",
                           iucn_sel = "All") {
  out <- df |> dplyr::filter(layer == layer_id)
  if (iucn_sel != "All") {
    # Filter by IUCN: keep areas that have at least one species
    # in the requested category
    if (iucn_sel == "Threatened")
      out <- out |> dplyr::filter(n_threatened > 0)
  }
  out
}

message(sprintf("=== TOTAL STARTUP: %.1fs ===\n", (proc.time()-t0)["elapsed"]))
