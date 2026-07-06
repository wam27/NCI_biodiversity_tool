setwd("Z:/NCI_2026")
require(stringr)
require(dplyr)
require(data.table)
library(arrow)

source("Scripts/Git/NCI_biodiversity_tool/base/complete_scripts/multi_ranges_fun6.R")
source("Scripts/Git/NCI_biodiversity_tool/base/birds/compute_metrics_v3.R")
source("Scripts/Git/NCI_biodiversity_tool/base/birds/enrich_richness_summary_v3.R")
source("Scripts/Git/NCI_biodiversity_tool/base/birds/compute_intersections_v3.R")
source("Scripts/Git/NCI_biodiversity_tool/base/birds/points_multi_V3.R")

# ─────────────────────────────────────────────────────────────────────────────
# LOAD SPATIAL LAYERS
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
# LOAD SPECIES MASTER TABLE
# ─────────────────────────────────────────────────────────────────────────────
HBW_ALL_MCEPB_FULL3 <- read.csv("Data/Lists/List of Birds/HBW_AVILIST_MCEPB_3473_v2.csv")
# fam                 <- read.csv("Data/Lists/List of Birds/family_eng_names.csv")
# 
# HBW_ALL_MCEPB_FULL3 <- HBW_ALL_MCEPB_FULL3 |>
#   left_join(fam |> distinct(sci_name, .keep_all = TRUE), by = "sci_name")

names(HBW_ALL_MCEPB_FULL3) <- tolower(names(HBW_ALL_MCEPB_FULL3))

HBW_dt <- as.data.table(HBW_ALL_MCEPB_FULL3)

# Boreal
HBW_dt <- HBW_dt[, .SD, .SDcols = unique(names(HBW_dt))]

boreal_migrants <- HBW_dt[
  grepl("N", rlm, fixed = TRUE) &
    mig == 1 &
    (is.na(sed) | sed != 1),
  unique(sci_name)
]

boreal_migrants <- unique(boreal_migrants)
cat("Final count:", length(boreal_migrants), "boreal migrants\n")

# ── Save slim species table for app use ───────────────────────────────────────
spp_slim <- HBW_ALL_MCEPB_FULL3 |>
  distinct(sci_name, .keep_all = TRUE) |>
  dplyr::select(
    sci_name, comm_name, family, family_english_name,
    order, category, endemic,  countries, range_area_km2,
    migration, population_trend
  ) |>
  mutate(
    iucn_group     = case_when(
      category %in% c("CR","EN","VU") ~ "Threatened",
      category == "NT"                ~ "Near Threatened",
      category == "LC"                ~ "Least Concern",
      category == "DD"                ~ "Data Deficient",
      TRUE                            ~ "Unknown"
    ),
    is_boreal = sci_name %in% boreal_migrants,
    endemic        = as.logical(endemic),
    range_area_km2 = as.numeric(range_area_km2)
  )

arrow::write_parquet(spp_slim, "Data/Lists/List of Birds/spp_slim.parquet")
cat("spp_slim saved:", nrow(spp_slim), "species,", ncol(spp_slim), "cols\n")


# ─────────────────────────────────────────────────────────────────────────────
# RANGES — STEP 1: SPATIAL INTERSECTION
# ─────────────────────────────────────────────────────────────────────────────
ranges <- vect(
  "Data/Ranges/BIRDS_HBW_Birdlife/species/BOTW_2025.gpkg",
  layer = "all_species"
)


ranges_n <- ranges[
  ranges$origin == 1 &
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
# RANGES — STEP 2: ENRICH WITH SPECIES ATTRIBUTES
# ─────────────────────────────────────────────────────────────────────────────
# Must happen BEFORE compute_intersections — that function needs category_list
# and range_km2_list which only exist after enrichment
rsum_enriched <- enrich_richness_summary(
  rsum     = rsum,
  spp_db   = spp_slim
)

# ─────────────────────────────────────────────────────────────────────────────
# RANGES — STEP 3: COMPUTE INTERSECTION AREAS FOR CRI
# Excludes country layer — CRI is not meaningful at country scale
# ─────────────────────────────────────────────────────────────────────────────
compute_intersections(
  rsum_enriched = rsum_enriched,   # FIX: enriched table, not raw rsum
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
# RANGES — STEP 4: COMPUTE ALL METRICS
# ─────────────────────────────────────────────────────────────────────────────
intersec <- "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/intersections/intersections_all_layers.csv"

metrics <- compute_metrics(
  rsum_enriched,
  intersections_file = intersec
)

# ─────────────────────────────────────────────────────────────────────────────
# RANGES — STEP 5: SAVE (drop list-columns — do not serialise to parquet)
# ─────────────────────────────────────────────────────────────────────────────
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
cat("Ranges metrics saved:", nrow(metrics_save), "rows,", ncol(metrics_save), "cols\n")
print(names(metrics_save))


# ─────────────────────────────────────────────────────────────────────────────
# OCCURRENCES — STEP 1: LOAD AND PREPARE
# ─────────────────────────────────────────────────────────────────────────────
occ_mcepb_full <- fread("Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_Master_full.csv")


# FIX: do NOT add range_area_km2 = NA — it does not exist in this table
# and adding it as NA breaks range metrics in compute_metrics
names(occ_mcepb_full) <- tolower(names(occ_mcepb_full))


duped_cols <- which(names(occ_mcepb_full) == "scientific_name")
names(occ_mcepb_full)[duped_cols[2]] <- "scient_name"

occ_mcepb_full_coord <- occ_mcepb_full%>%
  select(scientific_name,sci_name,latitude, longitude)

# ── Save slim occurrence species table for app use ────────────────────────────
occ_spp_slim <- occ_mcepb_full |>
  distinct(scientific_name, .keep_all = TRUE) |>
  dplyr::select(
    sci_name   = scientific_name,
    comm_name,
    family,
    family_english_name,
    order,
    category,
    endemic,
    #countries,
    migration,
    population_trend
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
    endemic = as.logical(endemic)
  )

occ_spp_slim <- occ_spp_slim |>
  dplyr::left_join(endemic_summary, by = "sci_name") |>
  dplyr::mutate(is_endemic_ebird = tidyr::replace_na(is_endemic_ebird, FALSE))

arrow::write_parquet(
  occ_spp_slim,
  "Data/Occurrences/eBird/eBird_AOI/occ_spp_slim.parquet"
)
cat("occ_spp_slim saved:", nrow(occ_spp_slim), "species,", ncol(occ_spp_slim), "cols\n")

# ─────────────────────────────────────────────────────────────────────────────
# OCCURRENCES — STEP 2: SPATIAL INTERSECTION
# ─────────────────────────────────────────────────────────────────────────────
occ_sv <- terra::vect(
  occ_mcepb_full_coord,
  geom = c("longitude", "latitude"),
  crs  = "EPSG:4326"
)

occ_sv <- vect("Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_Master_full.gpkg")

occ_results <- POINTS_MULTI(
  points = occ_sv,
  layers = layers
)

oc_sum <- occ_results$richness_summary
oc_spp <- occ_results$all_spp_pa

write.csv(oc_sum,"Data/Occurrences/eBird/eBird_AOI/occ_corredores_col.csv")

# ─────────────────────────────────────────────────────────────────────────────
# OCCURRENCES — STEP 3: ENRICH WITH SPECIES ATTRIBUTES
# Uses scientific_name as join key (not sci_name)
# ─────────────────────────────────────────────────────────────────────────────
rsum_enriched_occ <- enrich_richness_summary(
  rsum     = oc_sum,
  spp_db   = occ_spp_slim
)

# ─────────────────────────────────────────────────────────────────────────────
# OCCURRENCES — STEP 4: COMPUTE METRICS
# No intersections file — CRI not applicable to occurrences
# ─────────────────────────────────────────────────────────────────────────────
occ_metrics <- compute_metrics(rsum_enriched_occ)

# ─────────────────────────────────────────────────────────────────────────────
# OCCURRENCES — STEP 5: SAVE
# ─────────────────────────────────────────────────────────────────────────────
occ_metrics_save <- occ_metrics |> dplyr::select(-any_of(list_cols))

arrow::write_parquet(
  occ_metrics_save,
  "Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_AOI_v2.parquet"
)
cat("Occ metrics saved:", nrow(occ_metrics_save), "rows,", ncol(occ_metrics_save), "cols\n")
print(names(occ_metrics_save))
