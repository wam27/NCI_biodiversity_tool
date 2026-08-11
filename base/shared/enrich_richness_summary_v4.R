require(dplyr)
require(tidyr)

#______________________________________________________________________________
# ENRICH RICHNESS SUMMARY WITH SPECIES ATTRIBUTES
#
# v4 FIX (affects BIRDS as well as mammals): family_eng_list was always NA
# because of a Title-Case / lowercase mismatch against SPP_COLS. Corrected
# in both type_map and the summarise() call. Nothing else changed.
#______________________________________________________________________________
# PURPOSE:
#   Join species-level attributes from a species table onto the
#   richness_summary output of RANGES_MULTI or POINTS_MULTI.
#   One row per area is preserved. New columns contain lists of values —
#   one element per species present in that area.
#
# INPUTS:
#   rsum     : richness_summary data frame (from RANGES_MULTI or POINTS_MULTI)
#              must have: area_code, layer, spp_list
#   spp_db   : species attribute table
#              For ranges  : master species table (e.g. HBW_ALL_MCEPB_FULL3)
#                            join column = "sci_name" (default)
#              For occs    : occurrence table (e.g. occ_mcepb_full)
#                            join column = "scientific_name"
#   name_col : name of the species identifier column in spp_db
#              Default: "sci_name"  (ranges)
#              Use   : "scientific_name"  (occurrences)
#
# OUTPUT:
#   rsum with additional list-columns:
#     sci_names_list  — character  (species names, same order as all lists)
#     comm_name_list  — character  (common names)
#     category_list   — character  (IUCN category)
#     family_list     — character  (family)
#     family_eng_list — character  (family English name)
#     order_list      — character  (order)
#     migration_list  — character  (migration type)
#     trend_list      — character  (population trend)
#     range_km2_list  — numeric    (global range area km²)
#     endemic_list    — logical    (endemic flag)
#______________________________________________________________________________

SPP_COLS <- c(
  "range_area_km2",
  "comm_name",
  "category",
  "endemic",
  "is_endemic_ebird",
  "population_trend",
  "migration",
  "family",
  "family_english_name",
  "order",
  "is_boreal"          # TRUE/FALSE — Nearctic-Neotropical (boreal) migrant
)

enrich_richness_summary <- function(rsum, spp_db, name_col = "sci_name") {

  # ── Validate ──────────────────────────────────────────────────────────────
  stopifnot(
    "rsum must have 'spp_list'"  = "spp_list"  %in% names(rsum),
    "rsum must have 'area_code'" = "area_code" %in% names(rsum)
  )
  if (!name_col %in% names(spp_db))
    stop(sprintf("Column '%s' not found in spp_db. Check name_col argument.", name_col))

  missing_cols <- setdiff(SPP_COLS, names(spp_db))
  if (length(missing_cols) > 0)
    warning("Columns not found in spp_db — will be skipped: ",
            paste(missing_cols, collapse = ", "))

  # ── Slim species table ────────────────────────────────────────────────────
  use_cols <- intersect(SPP_COLS, names(spp_db))
  spp_slim <- spp_db |>
    dplyr::select(all_of(c(name_col, use_cols))) |>
    dplyr::distinct(.data[[name_col]], .keep_all = TRUE)

  # Coerce types explicitly for consistent list-column storage
  type_map <- list(
    endemic              = as.logical,
    is_endemic_ebird      = as.logical,
    is_boreal            = as.logical,
    range_area_km2       = as.numeric,
    category             = as.character,
    comm_name            = as.character,
    family               = as.character,
    family_english_name  = as.character,   # FIXED v4: was Family_English_name
    order                = as.character,
    migration            = as.character,
    population_trend     = as.character
  )
  for (col in intersect(names(type_map), names(spp_slim)))
    spp_slim[[col]] <- type_map[[col]](spp_slim[[col]])

  # ── Expand spp_list → long format ─────────────────────────────────────────
  long <- rsum |>
    dplyr::select(area_code, layer, spp_list) |>
    mutate(spp_name = strsplit(spp_list, "; ")) |>
    tidyr::unnest(spp_name) |>
    dplyr::select(-spp_list)

  # ── Join species attributes using name_col ────────────────────────────────
  long <- long |>
    left_join(spp_slim, by = setNames(name_col, "spp_name"))

  # ── Collapse to one row per area — list-columns ───────────────────────────
  list_summary <- long |>
    group_by(area_code, layer) |>
    summarise(
      sci_names_list  = list(spp_name),
      comm_name_list  = if ("comm_name"          %in% names(long)) list(comm_name)          else list(NA),
      category_list   = if ("category"            %in% names(long)) list(category)            else list(NA),
      family_list     = if ("family"              %in% names(long)) list(family)              else list(NA),
      # FIXED v4: tested "Family_English_name" while SPP_COLS declares
      # "family_english_name". The names never matched, so family_eng_list
      # was ALWAYS list(NA) — for birds as well as mammals.
      family_eng_list = if ("family_english_name" %in% names(long)) list(family_english_name) else list(NA),
      order_list      = if ("order"               %in% names(long)) list(order)               else list(NA),
      migration_list  = if ("migration"           %in% names(long)) list(migration)           else list(NA),
      trend_list      = if ("population_trend"    %in% names(long)) list(population_trend)    else list(NA),
      range_km2_list  = if ("range_area_km2"      %in% names(long)) list(range_area_km2)      else list(NA),
      endemic_list    = if ("endemic"             %in% names(long)) list(endemic)             else list(NA),
      endemic_ebird_list      = if ("is_endemic_ebird"      %in% names(long)) list(is_endemic_ebird)      else list(NA),
      boreal_list     = if ("is_boreal"           %in% names(long)) list(is_boreal)           else list(NA),
      .groups = "drop"
    )

  # ── Join back to rsum ─────────────────────────────────────────────────────
  rsum |>
    left_join(list_summary, by = c("area_code", "layer"))
}


#______________________________________________________________________________
# USAGE
#______________________________________________________________________________
#
# # For ranges (default — joins on sci_name):
# rsum_enriched <- enrich_richness_summary(
#   rsum     = range_results$richness_summary,
#   spp_db   = HBW_ALL_MCEPB_FULL3
# )
#
# # For occurrences (joins on scientific_name):
# occ_enriched <- enrich_richness_summary(
#   rsum     = occ_results$richness_summary,
#   spp_db   = occ_mcepb_full,
#   name_col = "scientific_name"
# )
