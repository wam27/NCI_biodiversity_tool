# =============================================================================
# build_master_data.R
# NCI Bird Conservation — Master Data Pipeline
# =============================================================================
# PURPOSE:
#   Builds all master parquet files required by the Shiny app:
#     1. spp_slim.parquet                       — species-level attributes (ranges)
#     2. master_bird_ranges_3473_v3.parquet     — area-level metrics (ranges)
#     3. occ_spp_slim.parquet                   — species attributes (eBird)
#     4. occ_mcepb_3445_AOI_v2.parquet          — area-level metrics (eBird)
#
# CHANGES FROM PREVIOUS VERSIONS:
#   - spp_slim endemic flag uses any(endemic) across duplicate rows per species,
#     fixing a bug where distinct(sci_name, .keep_all = TRUE) silently dropped
#     35 species whose first row had endemic = FALSE.
#   - Boreal migrant filter corrected: requires mig == 1 AND sed != 1
#     (not mig %in% c(1,2) which over-flagged Mexican residents).
#   - eBird-based endemism (is_endemic_ebird) added from official country
#     checklists, used for occurrence-based endemism in the app.
#   - WEGE replaces CRI/TII as conservation priority index.
#   - spp_slim.parquet now saved AFTER all joins (including eBird endemic),
#     ensuring is_endemic_ebird is present on disk for global.R.
# =============================================================================

setwd("Z:/NCI_2026")

require(stringr)
require(stringi)
require(dplyr)
require(data.table)
library(arrow)
library(terra)

source("Scripts/Git/NCI_biodiversity_tool/base/complete_scripts/multi_ranges_fun6.R")
source("Scripts/Git/NCI_biodiversity_tool/base/birds/compute_metrics_v3.R")
source("Scripts/Git/NCI_biodiversity_tool/base/birds/enrich_richness_summary_v3.R")
source("Scripts/Git/NCI_biodiversity_tool/base/birds/compute_intersections_v3.R")
source("Scripts/Git/NCI_biodiversity_tool/base/birds/points_multi_V3.R")


# =============================================================================
# 0. EBIRD COUNTRY-LIST ENDEMISM
# =============================================================================
# Official national bird checklists from eBird/Avibase.
# The "observations" column contains Spanish-language tags including "Endemico".
# We extract this to create is_endemic_ebird — the most authoritative
# ground-truth for country-level endemism.
# NOTE: includes 1 "Casi endemico" (near-endemic) species folded in with
# true endemics — negligible at this sample size, not split out separately.
# -----------------------------------------------------------------------------
species_1 <- read.csv("Data/Lists/List of Birds/eBird/eBird_Colombia.csv", stringsAsFactors = FALSE, encoding = 'latin1')
species_2 <- read.csv("Data/Lists/List of Birds/eBird/eBird_Ecuador.csv",  stringsAsFactors = FALSE, encoding = 'latin1')
species_3 <- read.csv("Data/Lists/List of Birds/eBird/eBird_Peru.csv",     stringsAsFactors = FALSE, encoding = 'latin1')
species_4 <- read.csv("Data/Lists/List of Birds/eBird/eBird_Bolivia.csv",  stringsAsFactors = FALSE, encoding = 'latin1')
species_5 <- read.csv("Data/Lists/List of Birds/eBird/eBird_Mexico.csv",   stringsAsFactors = FALSE, encoding = 'latin1')

country_tables <- list(
  Colombia = species_1,
  Ecuador  = species_2,
  Peru     = species_3,
  Bolivia  = species_4,
  Mexico   = species_5
)

flag_endemic <- function(df, country_name) {
  df |>
    transmute(
      sci_name  = sci_name,
      obs_clean = stri_trans_general(as.character(observations), "Latin-ASCII"),
      endemic_flag = grepl("endemic", obs_clean, ignore.case = TRUE),
      country   = country_name
    )
}

flagged_list <- purrr::imap(country_tables, flag_endemic)
all_flags    <- bind_rows(flagged_list)

# Verify matched text — should show only "Endemico ..." and "Casi endemico"
cat("-- EBIRD ENDEMIC FLAG VERIFICATION --\n")
all_flags |> filter(endemic_flag) |> distinct(obs_clean) |> pull(obs_clean) |> cat(sep = "\n")
cat("-------------------------------------\n")

endemic_summary <- all_flags |>
  group_by(sci_name) |>
  summarise(
    is_endemic_ebird  = any(endemic_flag),
    endemic_countries = paste(unique(country[endemic_flag]), collapse = "; "),
    .groups = "drop"
  )

cat("Species flagged endemic (eBird/official country lists):",
    sum(endemic_summary$is_endemic_ebird), "\n\n")


# =============================================================================
# 1. LOAD SPATIAL LAYERS
# =============================================================================
AOI1 <- vect("Data/CountryBoundaries/MCEPB_clean.gpkg")
AOI2 <- vect("Data/Protected_Areas/NCI_CA/202510_NCI_UdC_clean.gpkg")
AOI3 <- vect("Data/Protected_Areas/Programas/Programas_clean.gpkg")
AOI4 <- vect("Data/Protected_Areas/Potenciales/Potenciales_2026_2030_clean.gpkg")
AOI5 <- vect("Data/Protected_Areas/WDPA/WDPA_MCEPB_clean.gpkg")
AOI6 <- vect("Data/Protected_Areas/KBAsGlobal_2025_September_02/KBAsMCEPB_2025_clean.gpkg")

layers <- list(
  country     = AOI1,
  pa          = AOI2,
  programs    = AOI3,
  potenciales = AOI4,
  wdpa        = AOI5,
  kba         = AOI6
)


# =============================================================================
# 2. LOAD AND PREPARE SPECIES MASTER TABLE
# =============================================================================
# Using _v2.csv which already includes family_english_name — no fam join needed.
HBW_ALL_MCEPB_FULL3 <- read.csv("Data/Lists/List of Birds/HBW_AVILIST_MCEPB_3473_v2.csv")

names(HBW_ALL_MCEPB_FULL3) <- tolower(names(HBW_ALL_MCEPB_FULL3))

HBW_dt <- as.data.table(HBW_ALL_MCEPB_FULL3)
HBW_dt <- HBW_dt[, .SD, .SDcols = unique(names(HBW_dt))]   # drop duplicate cols


# =============================================================================
# 3. BOREAL MIGRANT FILTER — CORRECTED DEFINITION
# =============================================================================
# A Nearctic-Neotropical boreal migrant must satisfy ALL THREE criteria:
#
#   (a) grepl("N", rlm, fixed = TRUE)
#       Range overlaps the Nearctic realm.
#
#   (b) mig == 1
#       Long-distance migrant only (not partial migrant mig == 2).
#
#   (c) is.na(sed) | sed != 1
#       No resident populations. Excludes mixed mig=1 + sed=1 species.
# -----------------------------------------------------------------------------
boreal_migrants <- HBW_dt[
  grepl("N", rlm, fixed = TRUE) &
    mig == 1 &
    (is.na(sed) | sed != 1),
  unique(sci_name)
]

cat("\n-- BOREAL MIGRANT FILTER --\n")
cat("Total unique boreal migrants identified:", length(boreal_migrants), "\n")

# Sanity check: known false positives must be excluded
false_positives <- c(
  "Cyrtonyx montezumae",  "Trogon ambiguus",       "Toxostoma curvirostre",
  "Polioptila nigriceps", "Quiscalus mexicanus",   "Mimus polyglottos",
  "Haemorhous mexicanus", "Antrostomus arizonae",  "Antrostomus ridgwayi"
)
still_flagged <- intersect(false_positives, boreal_migrants)
cat("False positives still flagged:", length(still_flagged), "of",
    length(false_positives), "\n")
if (length(still_flagged) > 0) {
  warning("Boreal filter regression: false positives flagged:\n  ",
          paste(still_flagged, collapse = ", "))
}

# Sanity check: known genuine boreal migrants must be kept
genuine_boreal <- c(
  "Setophaga striata",      "Setophaga castanea",    "Catharus minimus",
  "Catharus ustulatus",     "Contopus cooperi",      "Empidonax alnorum",
  "Leiothlypis peregrina",  "Dolichonyx oryzivorus", "Mniotilta varia",
  "Seiurus aurocapilla"
)
retained <- intersect(genuine_boreal, boreal_migrants)
cat("Genuine boreal migrants retained:", length(retained), "of",
    length(genuine_boreal), "\n")
if (length(retained) < length(genuine_boreal)) {
  warning("Boreal filter regression: genuine migrants missing:\n  ",
          paste(setdiff(genuine_boreal, boreal_migrants), collapse = ", "))
}
cat("-------------------------------\n\n")


# =============================================================================
# 4. BUILD AND SAVE SPP_SLIM
# =============================================================================
# CRITICAL FIX: endemic flag uses any(endemic) across all rows per species.
# The old approach (distinct + select endemic) silently dropped 35 species
# whose first row had endemic = FALSE while a later row had TRUE.
# Correct unique endemic count: 419 (was 384 before fix).
# -----------------------------------------------------------------------------
HBW_clean <- HBW_ALL_MCEPB_FULL3[, !duplicated(names(HBW_ALL_MCEPB_FULL3))]

endemic_correct <- HBW_dt[, .(endemic = any(endemic, na.rm = TRUE)), by = sci_name]

spp_slim <- HBW_clean |>
  dplyr::distinct(sci_name, .keep_all = TRUE) |>
  dplyr::select(sci_name, comm_name, family, family_english_name,
                order, category, countries, range_area_km2,
                migration, population_trend) |>
  merge(endemic_correct, by = "sci_name") |>
  mutate(
    iucn_group     = case_when(
      category %in% c("CR","EN","VU") ~ "Threatened",
      category == "NT"                ~ "Near Threatened",
      category == "LC"                ~ "Least Concern",
      category == "DD"                ~ "Data Deficient",
      TRUE                            ~ "Unknown"
    ),
    is_boreal      = sci_name %in% boreal_migrants,
    endemic        = as.logical(endemic),
    range_area_km2 = as.numeric(range_area_km2)
  )

# Join eBird endemism BEFORE saving — is_endemic_ebird must be on disk
# for global.R's build_spp_level() to detect and override for occurrences.
spp_slim <- spp_slim |>
  left_join(endemic_summary, by = "sci_name") |>
  mutate(is_endemic_ebird = tidyr::replace_na(is_endemic_ebird, FALSE))

# Only count endemics for NCI countries — species endemic to
# non-NCI countries (BR, AR, PA, etc.) are not NCI's responsibility
nci_countries <- c("CO", "EC", "PE", "BO", "MX")
spp_slim <- spp_slim |>
  mutate(endemic = endemic & countries %in% nci_countries)

arrow::write_parquet(spp_slim, "Data/Lists/List of Birds/spp_slim.parquet")
cat("spp_slim saved: ", nrow(spp_slim), " species, ",
    ncol(spp_slim), " cols, ",
    sum(spp_slim$endemic),          " IUCN endemics, ",
    sum(spp_slim$is_endemic_ebird), " eBird endemics, ",
    sum(spp_slim$is_boreal),        " boreal\n", sep = "")


# =============================================================================
# 5. RANGES — SPATIAL INTERSECTION
# =============================================================================
cat("\n-- BUILDING RANGES METRICS --\n")

ranges <- vect(
  "Data/Ranges/BIRDS_HBW_Birdlife/species/BOTW_2025.gpkg",
  layer = "all_species"
)

# Filter to extant native breeding/non-breeding ranges only
ranges_n <- ranges[
  ranges$origin   == 1 &
    ranges$presence == 1 &
    ranges$seasonal <= 3,
]

out  <- RANGES_MULTI(
  ranges   = ranges_n,
  spp_name = ranges_n$sci_name,
  layers   = layers
)

rsum <- out$richness_summary


# =============================================================================
# 6. RANGES — ENRICH WITH SPECIES ATTRIBUTES
# =============================================================================
# Must run BEFORE compute_intersections (which needs category_list and
# range_km2_list — both produced by enrichment).
rsum_enriched <- enrich_richness_summary(
  rsum   = rsum,
  spp_db = spp_slim
)


# =============================================================================
# 7. RANGES — COMPUTE INTERSECTION AREAS FOR WEGE
# =============================================================================
# Country layer excluded — WEGE at country scale is not meaningful.
compute_intersections(
  rsum_enriched = rsum_enriched,
  ranges        = ranges_n,
  layers        = list(
    pa          = AOI2,
    programs    = AOI3,
    potenciales = AOI4,
    wdpa        = AOI5,
    kba         = AOI6
  )
)


# =============================================================================
# 8. RANGES — COMPUTE ALL METRICS
# =============================================================================
intersec <- "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/intersections/intersections_all_layers.csv"

metrics <- compute_metrics(
  rsum_enriched,
  intersections_file = intersec
)


# =============================================================================
# 9. RANGES — SAVE (drop list-columns; do not serialise to parquet)
# =============================================================================
list_cols <- c("sci_names_list", "comm_name_list", "category_list",
               "family_list",    "family_eng_list", "order_list",
               "migration_list", "trend_list",      "range_km2_list",
               "endemic_list",   "boreal_list",
               "endemic_ebird_list")

metrics_save <- metrics |> dplyr::select(-any_of(list_cols))

arrow::write_parquet(
  metrics_save,
  "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/master_bird_ranges_3473_v3.parquet"
)
cat("Ranges metrics saved: ", nrow(metrics_save), " rows, ",
    ncol(metrics_save), " cols\n", sep = "")
cat("Columns:", paste(names(metrics_save), collapse = ", "), "\n")

# Sanity checks
if ("n_boreal" %in% names(metrics_save)) {
  cat("n_boreal range: ",
      min(metrics_save$n_boreal, na.rm = TRUE), " - ",
      max(metrics_save$n_boreal, na.rm = TRUE),
      " (median ", median(metrics_save$n_boreal, na.rm = TRUE), ")\n", sep = "")
}
if ("wege" %in% names(metrics_save)) {
  pos <- metrics_save$wege[metrics_save$wege > 0]
  cat("WEGE range: ",
      round(min(pos, na.rm = TRUE), 4), " - ",
      round(max(pos, na.rm = TRUE), 4),
      " (", length(pos), " areas with WEGE > 0)\n", sep = "")
}


# =============================================================================
# 10. OCCURRENCES — LOAD AND PREPARE
# =============================================================================
cat("\n-- BUILDING OCCURRENCES METRICS --\n")

occ_mcepb_full <- fread(
  "Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_Master_full.csv"
)

#cat("Loaded:", nrow(occ_mcepb_full), "rows,", ncol(occ_mcepb_full), "cols\n")

# IMPORTANT: do NOT add range_area_km2 = NA here. eBird occurrences have no
# range polygons — adding it as NA would break range-based metrics.
names(occ_mcepb_full) <- tolower(names(occ_mcepb_full))

# Fix duplicate scientific_name column
duped_cols <- which(names(occ_mcepb_full) == "scientific_name")
if (length(duped_cols) > 1)
  names(occ_mcepb_full)[duped_cols[2]] <- "scient_name"


# =============================================================================
# 11. BUILD AND SAVE OCC_SPP_SLIM
# =============================================================================
occ_spp_slim <- occ_mcepb_full |>
  distinct(scientific_name, .keep_all = TRUE) |>
  dplyr::select(
    sci_name = scientific_name,
    comm_name, family, family_english_name, order,
    category, endemic, migration, population_trend
    # range_area_km2 intentionally omitted — not available for occurrences
  ) |>
  mutate(
    iucn_group = case_when(
      category %in% c("CR","EN","VU") ~ "Threatened",
      category == "NT"                ~ "Near Threatened",
      category == "LC"                ~ "Least Concern",
      category == "DD"                ~ "Data Deficient",
      TRUE                            ~ "Unknown"
    ),
    is_boreal = sci_name %in% boreal_migrants,
    endemic   = as.logical(endemic)
  )

# Join eBird endemism BEFORE saving
occ_spp_slim <- occ_spp_slim |>
  dplyr::left_join(endemic_summary, by = "sci_name") |>
  dplyr::mutate(is_endemic_ebird = tidyr::replace_na(is_endemic_ebird, FALSE))

arrow::write_parquet(
  occ_spp_slim,
  "Data/Occurrences/eBird/eBird_AOI/occ_spp_slim.parquet"
)
cat("occ_spp_slim saved: ", nrow(occ_spp_slim), " species, ",
    ncol(occ_spp_slim), " cols, ",
    sum(occ_spp_slim$is_endemic_ebird), " eBird endemics, ",
    sum(occ_spp_slim$is_boreal), " boreal\n", sep = "")


# =============================================================================
# 12. OCCURRENCES — SPATIAL INTERSECTION
# =============================================================================
# Load pre-built occurrence gpkg (avoids re-creating SpatVector from CSV)
occ_sv <- terra::vect(
  occ_mcepb_full[, .(scientific_name, latitude, longitude)],
  geom = c("longitude", "latitude"),
  crs  = "EPSG:4326"
)

#cat("Occurrence points:", nrow(occ_sv), "\n")
#occ_sv <- vect("Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_Master_full.gpkg")



occ_results <- POINTS_MULTI(
  points = occ_sv,
  layers = layers

  
  )

oc_sum <- occ_results$richness_summary
write.csv(oc_sum, "Data/Occurrences/eBird/eBird_AOI/occ_corredores_col.csv")


# =============================================================================
# 13. OCCURRENCES — ENRICH WITH SPECIES ATTRIBUTES
# =============================================================================
rsum_enriched_occ <- enrich_richness_summary(
  rsum   = oc_sum,
  spp_db = occ_spp_slim
)


# =============================================================================
# 14. OCCURRENCES — COMPUTE METRICS
# =============================================================================
# No intersections file — WEGE not applicable to occurrence data
# (no range polygons, so no global-range overlap can be computed).
occ_metrics <- compute_metrics(rsum_enriched_occ)


# =============================================================================
# 15. OCCURRENCES — SAVE
# =============================================================================
occ_metrics_save <- occ_metrics |> dplyr::select(-any_of(list_cols))

arrow::write_parquet(
  occ_metrics_save,
  "Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_AOI_v2.parquet"
)
cat("Occ metrics saved: ", nrow(occ_metrics_save), " rows, ",
    ncol(occ_metrics_save), " cols\n", sep = "")
cat("Columns:", paste(names(occ_metrics_save), collapse = ", "), "\n")

if ("n_boreal" %in% names(occ_metrics_save)) {
  cat("n_boreal range: ",
      min(occ_metrics_save$n_boreal, na.rm = TRUE), " - ",
      max(occ_metrics_save$n_boreal, na.rm = TRUE),
      " (median ", median(occ_metrics_save$n_boreal, na.rm = TRUE), ")\n", sep = "")
}


# =============================================================================
# PIPELINE COMPLETE
# =============================================================================
cat("\n=== PIPELINE COMPLETE ===\n")
cat("Boreal migrants:      ", length(boreal_migrants), "\n")
cat("IUCN endemics:        ", sum(spp_slim$endemic), "\n")
cat("eBird endemics:       ", sum(endemic_summary$is_endemic_ebird), "\n")
cat("Files written:         4 parquet files\n")
