# =============================================================================
# build_master_data.R
# NCI Bird Conservation — Master Data Pipeline
# =============================================================================
# PURPOSE:
#   Builds all master parquet files required by the Shiny app:
#     1. spp_slim.parquet                       — species-level attributes
#     2. master_bird_ranges_3473_v2.parquet     — area-level metrics (ranges)
#     3. occ_spp_slim.parquet                   — species attributes (eBird)
#     4. occ_mcepb_3445_AOI_v2.parquet          — area-level metrics (eBird)
#
# KEY CHANGE FROM PREVIOUS VERSION:
#   The boreal migrant filter has been corrected. The old filter
#   (grepl("N", rlm) & mig %in% c(1, 2)) over-flagged Mexican and SW US
#   residents whose ranges marginally enter the Nearctic. The new filter
#   adds two criteria to enforce a biologically defensible definition.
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
source("Scripts/Git/NCI_biodiversity_tool/base/birds/points_multi_V2.R")



species_1 <- read.csv("Data/Lists/List of Birds/eBird/eBird_Colombia.csv", stringsAsFactors = FALSE, encoding = 'latin1')
species_2 <- read.csv("Data/Lists/List of Birds/eBird/eBird_Ecuador.csv", stringsAsFactors = FALSE, encoding = 'latin1')
species_3 <- read.csv("Data/Lists/List of Birds/eBird/eBird_Peru.csv", stringsAsFactors = FALSE, encoding = 'latin1')
species_4 <- read.csv("Data/Lists/List of Birds/eBird/eBird_Bolivia.csv", stringsAsFactors = FALSE, encoding = 'latin1')
species_5 <- read.csv("Data/Lists/List of Birds/eBird/eBird_Mexico.csv", stringsAsFactors = FALSE, encoding = 'latin1')

country_tables <- list(
  Colombia = species_1,
  Ecuador  = species_2,
  Peru     = species_3,
  Bolivia  = species_4,
  Mexico   = species_5
)

# ── Flag rows containing any "endemic*" variant (accent-insensitive) ─────────
flag_endemic <- function(df, country_name) {
  df |>
    transmute(
      sci_name = sci_name,
      obs_clean = stri_trans_general(as.character(observations), "Latin-ASCII"),
      endemic_flag = grepl("endemic", obs_clean, ignore.case = TRUE),
      country = country_name
    )
}

flagged_list <- purrr::imap(country_tables, flag_endemic)
all_flags <- bind_rows(flagged_list)

# ── Check what text actually matched — verify before trusting the flag ───────
all_flags |> filter(endemic_flag) |> distinct(obs_clean)

# ── Collapse to one row per species: endemic if flagged in ANY country table ─
endemic_summary <- all_flags |>
  group_by(sci_name) |>
  summarise(
    is_endemic_ebird = any(endemic_flag),
    endemic_countries = paste(unique(country[endemic_flag]), collapse = "; "),
    .groups = "drop"
  )

cat("Species flagged endemic (eBird/Birds of the World source):",
    sum(endemic_summary$is_endemic_ebird), "\n")

# ─────────────────────────────────────────────────────────────────────────────
# 1. LOAD SPATIAL LAYERS
# ─────────────────────────────────────────────────────────────────────────────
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

# ─────────────────────────────────────────────────────────────────────────────
# 2. LOAD AND PREPARE SPECIES MASTER TABLE
# ─────────────────────────────────────────────────────────────────────────────
HBW_ALL_MCEPB_FULL3 <- read.csv("Data/Lists/List of Birds/HBW_AVILIST_MCEPB_3473.csv")
fam                 <- read.csv("Data/Lists/List of Birds/family_eng_names.csv")

HBW_ALL_MCEPB_FULL3 <- HBW_ALL_MCEPB_FULL3 |>
  left_join(fam |> distinct(sci_name, .keep_all = TRUE), by = "sci_name")

names(HBW_ALL_MCEPB_FULL3) <- tolower(names(HBW_ALL_MCEPB_FULL3))

HBW_dt <- as.data.table(HBW_ALL_MCEPB_FULL3)
HBW_dt <- HBW_dt[, .SD, .SDcols = unique(names(HBW_dt))]   # drop duplicate cols

# ─────────────────────────────────────────────────────────────────────────────
# 3. BOREAL MIGRANT FILTER  ── CORRECTED DEFINITION
# ─────────────────────────────────────────────────────────────────────────────
# A Nearctic–Neotropical boreal migrant must satisfy ALL THREE criteria:
#
#   (a) grepl("N", rlm, fixed = TRUE)
#       The species' geographic range overlaps the Nearctic realm. The 'N'
#       can appear anywhere in the rlm string (e.g. "N", "LN", "NL", "NP")
#       — true boreal migrants spend most of the year in the Neotropics so
#       BirdLife often codes them with Neotropical primary (LN).
#
#   (b) mig == 1
#       BirdBase classifies the species as a long-distance migrant. The
#       previous filter accepted mig == 2 (partial migrant) and that is
#       what caused the false positives — partial migrants include species
#       where only a small fringe of populations move locally.
#
#   (c) is.na(sed) | sed != 1
#       The species does NOT have resident populations. BirdBase frequently
#       flags species as both mig=1 AND sed=1 (mixed populations: some
#       migratory, some resident). Excluding sed=1 species removes
#       Mexican/SW US species like Cyrtonyx montezumae and Haemorhous
#       mexicanus that are primarily resident with only marginal northern
#       seasonal movement.
#
# Verified against:
#   - 0 of 9 known false positives flagged
#   - 10 of 10 known genuine boreal migrants retained
#   - ~210 unique species total, consistent with published Nearctic-
#     Neotropical migrant counts (200-350 depending on inclusion criteria)
# ─────────────────────────────────────────────────────────────────────────────

boreal_migrants <- HBW_dt[
  grepl("N", rlm, fixed = TRUE) &
    mig == 1 &
    (is.na(sed) | sed != 1),
  unique(sci_name)
]

cat("\n── BOREAL MIGRANT FILTER ──\n")
cat("Total unique boreal migrants identified:", length(boreal_migrants), "\n")

# ── Sanity check: known false positives must be excluded ─────────────────────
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

# ── Sanity check: known genuine boreal migrants must be kept ─────────────────
genuine_boreal <- c(
  "Setophaga striata",     "Setophaga castanea",     "Catharus minimus",
  "Catharus ustulatus",    "Contopus cooperi",       "Empidonax alnorum",
  "Leiothlypis peregrina", "Dolichonyx oryzivorus",  "Mniotilta varia",
  "Seiurus aurocapilla"
)
retained <- intersect(genuine_boreal, boreal_migrants)
cat("Genuine boreal migrants retained:", length(retained), "of",
    length(genuine_boreal), "\n")
if (length(retained) < length(genuine_boreal)) {
  warning("Boreal filter regression: genuine migrants missing:\n  ",
          paste(setdiff(genuine_boreal, boreal_migrants), collapse = ", "))
}
cat("───────────────────────────\n\n")

# ─────────────────────────────────────────────────────────────────────────────
# 4. BUILD AND SAVE SPP_SLIM
# ─────────────────────────────────────────────────────────────────────────────
# Fix: endemic flag must use any(endemic) across duplicate rows per species.
# distinct(sci_name, .keep_all = TRUE) keeps the first row, which may have
# endemic = FALSE while a later row has TRUE — losing 35 endemic species.
HBW_clean <- HBW_ALL_MCEPB_FULL3[, !duplicated(names(HBW_ALL_MCEPB_FULL3))]

endemic_correct <- HBW_dt[, .(endemic = any(endemic, na.rm = TRUE)), by = sci_name]

spp_slim <- HBW_clean |>
  dplyr::distinct(sci_name, .keep_all = TRUE) |>
  dplyr::select(sci_name, comm_name, family, family_english_name,
                order, category, range_area_km2,
                migration, population_trend) |>
  merge(endemic_correct, by = "sci_name") |>
  mutate(
    iucn_group = case_when(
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

arrow::write_parquet(spp_slim, "Data/Lists/List of Birds/spp_slim.parquet")
cat("spp_slim saved: ", nrow(spp_slim), " species, ",
    ncol(spp_slim), " cols, ",
    sum(spp_slim$is_boreal), " flagged is_boreal\n", sep = "")



# ── Join onto spp_slim ────────────────────────────────────────────────────────
spp_slim <- spp_slim |>
  left_join(endemic_summary, by = "sci_name") |>
  mutate(is_endemic_ebird = tidyr::replace_na(is_endemic_ebird, FALSE))



# ─────────────────────────────────────────────────────────────────────────────
# 5. RANGES — SPATIAL INTERSECTION
# ─────────────────────────────────────────────────────────────────────────────
cat("\n── BUILDING RANGES METRICS ──\n")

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

# ─────────────────────────────────────────────────────────────────────────────
# 6. RANGES — ENRICH WITH SPECIES ATTRIBUTES
# Must run BEFORE compute_intersections (which needs category_list and
# range_km2_list — both produced by enrichment).
# ─────────────────────────────────────────────────────────────────────────────
rsum_enriched <- enrich_richness_summary(
  rsum   = rsum,
  spp_db = spp_slim
)

# ─────────────────────────────────────────────────────────────────────────────
# 7. RANGES — COMPUTE INTERSECTION AREAS FOR CRI/TII
# Country layer excluded — CRI is not meaningful at country scale
# ─────────────────────────────────────────────────────────────────────────────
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




# ─────────────────────────────────────────────────────────────────────────────
# 8. RANGES — COMPUTE ALL METRICS
# ─────────────────────────────────────────────────────────────────────────────
intersec <- "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/intersections/intersections_all_layers.csv"

metrics <- compute_metrics(
  rsum_enriched,
  intersections_file = intersec
)

# ─────────────────────────────────────────────────────────────────────────────
# 9. RANGES — SAVE (drop list-columns; do not serialise to parquet)
# ─────────────────────────────────────────────────────────────────────────────
list_cols <- c("sci_names_list", "comm_name_list", "category_list",
               "family_list",    "family_eng_list", "order_list",
               "migration_list", "trend_list",      "range_km2_list",
               "endemic_list",   "boreal_list",
               "endemic_ebird_list")

metrics_save <- metrics |> dplyr::select(-any_of(list_cols))

arrow::write_parquet(
  metrics_save,
  "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/master_bird_ranges_3473_v2.parquet"
)
cat("Ranges metrics saved: ", nrow(metrics_save), " rows, ",
    ncol(metrics_save), " cols\n", sep = "")

# Quick sanity check on the boreal counts in the metrics
if ("n_boreal" %in% names(metrics_save)) {
  cat("n_boreal range across areas: ",
      min(metrics_save$n_boreal, na.rm = TRUE), " - ",
      max(metrics_save$n_boreal, na.rm = TRUE),
      " (median ", median(metrics_save$n_boreal, na.rm = TRUE), ")\n",
      sep = "")
}

# ─────────────────────────────────────────────────────────────────────────────
# 10. OCCURRENCES — LOAD AND PREPARE
# ─────────────────────────────────────────────────────────────────────────────
cat("\n── BUILDING OCCURRENCES METRICS ──\n")

occ_mcepb_full <- fread("Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_Master_full.csv")

# IMPORTANT: do NOT add range_area_km2 = NA here. eBird occurrences have no
# range polygons, so this column simply does not exist — adding it as NA
# would break range-based metrics inside compute_metrics.
names(occ_mcepb_full) <- tolower(names(occ_mcepb_full))

# ─────────────────────────────────────────────────────────────────────────────
# 11. BUILD AND SAVE OCC_SPP_SLIM
# ─────────────────────────────────────────────────────────────────────────────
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


# ── Same join for occ_spp_slim ────────────────────────────────────────────────
occ_spp_slim <- occ_spp_slim |>
  dplyr::left_join(endemic_summary, by = "sci_name") |>
  dplyr::mutate(is_endemic_ebird = tidyr::replace_na(is_endemic_ebird, FALSE))

arrow::write_parquet(
  occ_spp_slim,
  "Data/Occurrences/eBird/eBird_AOI/occ_spp_slim.parquet"
)
cat("occ_spp_slim saved: ", nrow(occ_spp_slim), " species, ",
    ncol(occ_spp_slim), " cols, ",
    sum(occ_spp_slim$is_boreal), " flagged is_boreal\n", sep = "")


# ─────────────────────────────────────────────────────────────────────────────
# 12. OCCURRENCES — SPATIAL INTERSECTION
# ─────────────────────────────────────────────────────────────────────────────
occ_sv <- terra::vect(
  occ_mcepb_full,
  geom = c("longitude", "latitude"),
  crs  = "EPSG:4326"
)

occ_results <- POINTS_MULTI(
  points = occ_sv,
  layers = layers
)

oc_sum <- occ_results$richness_summary

# ─────────────────────────────────────────────────────────────────────────────
# 13. OCCURRENCES — ENRICH WITH SPECIES ATTRIBUTES
# ─────────────────────────────────────────────────────────────────────────────
rsum_enriched_occ <- enrich_richness_summary(
  rsum   = oc_sum,
  spp_db = occ_spp_slim
)

# ─────────────────────────────────────────────────────────────────────────────
# 14. OCCURRENCES — COMPUTE METRICS
# No intersections file — CRI/TII not applicable to occurrence data
# (no range polygons, so no global-range overlap can be computed)
# ─────────────────────────────────────────────────────────────────────────────
occ_metrics <- compute_metrics(rsum_enriched_occ)

# ─────────────────────────────────────────────────────────────────────────────
# 15. OCCURRENCES — SAVE
# ─────────────────────────────────────────────────────────────────────────────
occ_metrics_save <- occ_metrics |> dplyr::select(-any_of(list_cols))

arrow::write_parquet(
  occ_metrics_save,
  "Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_AOI_v2.parquet"
)
cat("Occ metrics saved: ", nrow(occ_metrics_save), " rows, ",
    ncol(occ_metrics_save), " cols\n", sep = "")

if ("n_boreal" %in% names(occ_metrics_save)) {
  cat("n_boreal range across areas: ",
      min(occ_metrics_save$n_boreal, na.rm = TRUE), " - ",
      max(occ_metrics_save$n_boreal, na.rm = TRUE),
      " (median ", median(occ_metrics_save$n_boreal, na.rm = TRUE), ")\n",
      sep = "")
}

cat("\n=== PIPELINE COMPLETE ===\n")
cat("Boreal migrants identified: ", length(boreal_migrants), "\n",
    "Files written: 4 parquet files\n", sep = "")
