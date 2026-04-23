require(dplyr)
require(tidyr)

#______________________________________________________________________________
# ENRICH RICHNESS SUMMARY WITH SPECIES ATTRIBUTES
#______________________________________________________________________________
# PURPOSE:
#   Join species-level attributes from a master species table onto the
#   richness_summary output of RANGES_MULTI.
#   One row per area is preserved. New columns contain lists of values —
#   one element per species present in that area.
#
# INPUTS:
#   rsum     : richness_summary data frame from RANGES_MULTI
#              must have columns: area_code, layer, spp_list
#   spp_db   : species master table (e.g. HBW_ALL_MCEPB_FULL3)
#              must have column: sci_name
#
# OUTPUT:
#   rsum with additional list-columns:
#     sci_names_list     — character list  (species in area, same order as all lists)
#     comm_name_list     — character list  (common names)
#     category_list      — character list  (IUCN category)
#     family_list        — character list  (family)
#     family_eng_list    — character list  (family English name)
#     order_list         — character list  (order)
#     migration_list     — character list  (migration type)
#     trend_list         — character list  (population trend)
#     range_km2_list     — numeric list    (global range area km²)
#     endemic_list       — logical list    (endemic flag)
#______________________________________________________________________________

SPP_COLS <- c(
  "sci_name",
  "range_area_km2",
  "comm_name",
  "category",
  "endemic",
  "population_trend",
  "migration",
  "family",
  "Family_English_name",
  "order"
)

enrich_richness_summary <- function(rsum, spp_db) {

  # ── Validate ──────────────────────────────────────────────────────────────
  stopifnot(
    "rsum must have 'spp_list'"   = "spp_list"  %in% names(rsum),
    "rsum must have 'area_code'"  = "area_code" %in% names(rsum),
    "spp_db must have 'sci_name'" = "sci_name"  %in% names(spp_db)
  )

  missing_cols <- setdiff(SPP_COLS[-1], names(spp_db))
  if (length(missing_cols) > 0) {
    warning("Columns not found in spp_db and will be skipped: ",
            paste(missing_cols, collapse = ", "))
  }

  # ── Slim species table to needed columns only ─────────────────────────────
  use_cols  <- intersect(SPP_COLS, names(spp_db))
  spp_slim  <- spp_db |>
    dplyr::select(all_of(use_cols)) |>
    dplyr::distinct(sci_name, .keep_all = TRUE)

  # Coerce types explicitly so list-columns have consistent storage types
  if ("endemic"         %in% names(spp_slim))
    spp_slim$endemic         <- as.logical(spp_slim$endemic)
  if ("range_area_km2"  %in% names(spp_slim))
    spp_slim$range_area_km2  <- as.numeric(spp_slim$range_area_km2)
  if ("category"        %in% names(spp_slim))
    spp_slim$category        <- as.character(spp_slim$category)
  if ("comm_name"       %in% names(spp_slim))
    spp_slim$comm_name       <- as.character(spp_slim$comm_name)
  if ("family"          %in% names(spp_slim))
    spp_slim$family          <- as.character(spp_slim$family)
  if ("Family_English_name" %in% names(spp_slim))
    spp_slim$Family_English_name <- as.character(spp_slim$Family_English_name)
  if ("order"           %in% names(spp_slim))
    spp_slim$order           <- as.character(spp_slim$order)
  if ("migration"       %in% names(spp_slim))
    spp_slim$migration       <- as.character(spp_slim$migration)
  if ("population_trend" %in% names(spp_slim))
    spp_slim$population_trend <- as.character(spp_slim$population_trend)

  # ── Expand spp_list into long format ──────────────────────────────────────
  # Each area → one row per species → join attributes → collapse back to lists
  long <- rsum |>
    dplyr::select(area_code, layer, spp_list) |>
    mutate(sci_name = strsplit(spp_list, "; ")) |>
    tidyr::unnest(sci_name) |>
    dplyr::select(-spp_list)

  # ── Join species attributes ───────────────────────────────────────────────
  long <- long |>
    left_join(spp_slim, by = "sci_name")

  # ── Collapse back to one row per area — list-columns ─────────────────────
  list_summary <- long |>
    group_by(area_code, layer) |>
    summarise(
      sci_names_list  = list(sci_name),
      comm_name_list  = if ("comm_name"           %in% names(long)) list(comm_name)           else list(NA),
      category_list   = if ("category"             %in% names(long)) list(category)             else list(NA),
      family_list     = if ("family"               %in% names(long)) list(family)               else list(NA),
      family_eng_list = if ("Family_English_name"  %in% names(long)) list(Family_English_name)  else list(NA),
      order_list      = if ("order"                %in% names(long)) list(order)                else list(NA),
      migration_list  = if ("migration"            %in% names(long)) list(migration)            else list(NA),
      trend_list      = if ("population_trend"     %in% names(long)) list(population_trend)     else list(NA),
      range_km2_list  = if ("range_area_km2"       %in% names(long)) list(range_area_km2)       else list(NA),
      endemic_list    = if ("endemic"              %in% names(long)) list(endemic)              else list(NA),
      .groups = "drop"
    )

  # ── Join back to rsum ─────────────────────────────────────────────────────
  rsum |>
    left_join(list_summary, by = c("area_code", "layer"))
}

