
setwd("Z:/NCI_2026")
require(stringr)
library(arrow)

source("Scripts/Git/NCI_biodiversity_tool/base/complete_scripts/multi_ranges_fun6.R")
source("Scripts/Git/NCI_biodiversity_tool/base/birds/compute_metrics_v2.R")
source("Scripts/Git/NCI_biodiversity_tool/base/birds/enrich_richness_summary_v2.R")
source("Scripts/Git/NCI_biodiversity_tool/base/birds/compute_intersections_v3.R")
source("Scripts/Git/NCI_biodiversity_tool/base/birds/points_multi_V2.R")

# Step 1: load raw SpatVectors as before
AOI1 <- vect("Data/CountryBoundaries/MCEPB_clean.gpkg")
AOI2 <- vect("Data/Protected_Areas/NCI_CA/202510_NCI_UdC_clean.gpkg")
AOI3 <- vect("Data/Protected_Areas/Programas/Programas_clean.gpkg")
AOI4 <- vect("Data/Protected_Areas/Potenciales/Potenciales_2026_2030_clean.gpkg")
AOI5 <- vect("Data/Protected_Areas/WDPA/WDPA_MCEPB_clean.gpkg")
AOI6 <- vect("Data/Protected_Areas/KBAsGlobal_2025_September_02/KBAsMCEPB_2025_clean.gpkg")

#____________________________________________________
# RANGES 
#____________________________________________________
ranges <- vect(
  "Data/Ranges/BIRDS_HBW_Birdlife/species/BOTW_2025.gpkg", layer = "all_species"    # Species ranges
)

MDD_Global_Ranges <- vect("Data/Ranges/MAMMALS_MDD/MDD_Global.gpkg")

Global_Ranges1 <- vect("Data/Ranges/MAMMALS_IUCN/MAMMALS_PART1.shp")
Global_Ranges2 <- vect("Data/Ranges/MAMMALS_IUCN/MAMMALS_PART2.shp")

Global_Ranges_Total <- rbind(Global_Ranges1,Global_Ranges2)

ranges_n <- Global_Ranges_Total[
  Global_Ranges_Total$origin == 1 &
    Global_Ranges_Total$presence == 1 &
    Global_Ranges_Total$seasonal <= 3,
]



layers <- list(
  country     = AOI1,
  pa          = AOI2,
  programs    = AOI3,
  potenciales = AOI4,
  wdpa        = AOI5,
  kba         = AOI6   
  
)


out_mdd <- RANGES_MULTI(ranges    = MDD_Global_Ranges,
                    spp_name  = MDD_Global_Ranges$sciname,
                    layers    = layers)

# # Access results:
rsum<-out$richness_summary

HBW_ALL_MCEPB_FULL3<-read.csv("Data/Lists/List of Birds/HBW_AVILIST_MCEPB_3473.csv")

fam<-read.csv("Data/Lists/List of Birds/family_eng_names.csv")


HBW_ALL_MCEPB_FULL3<-HBW_ALL_MCEPB_FULL3%>%
  left_join(fam%>%
              distinct(sci_name, .keep_all = TRUE), 
            by= 'sci_name')

names(HBW_ALL_MCEPB_FULL3) <- tolower(names(HBW_ALL_MCEPB_FULL3))

spp_slim <- HBW_ALL_MCEPB_FULL3 |>
  distinct(sci_name, .keep_all = TRUE) |>
  dplyr::select(
    sci_name, comm_name, family, family_english_name,
    order, category, endemic, range_area_km2,
    migration, population_trend
  ) |>
  mutate(
    iucn_group = case_when(
      category %in% c("CR","EN","VU") ~ "Threatened",
      category == "NT"                ~ "Near Threatened",
      category == "LC"                ~ "Least Concern",
      category == "DD"                ~ "Data Deficient",
      TRUE                            ~ "Unknown"
    ),
    endemic   = as.logical(endemic),
    range_area_km2 = as.numeric(range_area_km2)
  )

# Save — this is all global.R ever needs to load
arrow::write_parquet(
  spp_slim,
  "Data/Lists/List of Birds/spp_slim.parquet"
)

cat("spp_slim saved:", nrow(spp_slim), "species,", ncol(spp_slim), "columns\n")
print(names(spp_slim))


#Join ecological data for each species
rsum_enriched <- enrich_richness_summary(
  rsum   = rsum,
  spp_db = HBW_ALL_MCEPB_FULL3
)


# Compute intersections to calculate threat responsibility index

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


intersec = "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/intersections/intersections_all_layers.csv"

# Compute all metrics from richness output:
metrics <- compute_metrics(
    rsum_enriched,
    intersections_file = intersec
  )

# Columns to DROP before saving — list-columns that don't serialise
list_cols <- c("sci_names_list", "comm_name_list", "category_list",
               "family_list", "family_eng_list", "order_list",
               "migration_list", "trend_list", "range_km2_list",
               "endemic_list")

# ── Save ranges metrics ───────────────────────────────────────────────────────
metrics_save <- metrics |>
  dplyr::select(-any_of(list_cols), -richness_per_100ha)

arrow::write_parquet(
  metrics_save,
  "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/master_bird_ranges_3473_v2.parquet"
)

cat("Ranges metrics saved:", nrow(metrics_save), "rows,", ncol(metrics_save), "cols\n")
cat("Columns:\n"); print(names(metrics_save))


#____________________________________________________
# POINTS 
#____________________________________________________

occ_mcepb_full<-fread("Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_Master_full.csv")

names(occ_mcepb_full) <- tolower(names(occ_mcepb_full))

# Slim to one row per species — only columns the app needs
occ_spp_slim <- occ_mcepb_full |>
  distinct(scientific_name, .keep_all = TRUE) |>
  dplyr::select(
    sci_name        = scientific_name,   # standardise to sci_name as join key
    comm_name,
    family,
    family_english_name,
    order,
    category,
    endemic,
    migration,
    population_trend
  ) |>
  mutate(
    iucn_group = case_when(
      category %in% c("CR","EN","VU") ~ "Threatened",
      category == "NT"                ~ "Near Threatened",
      category == "LC"                ~ "Least Concern",
      category == "DD"                ~ "Data Deficient",
      TRUE                            ~ "Unknown"
    ),
    endemic        = as.logical(endemic)
  )

arrow::write_parquet(
  occ_spp_slim,
  "Data/Occurrences/eBird/eBird_AOI/occ_spp_slim.parquet"
)

# ── Convert to SpatVector ─────────────────────────────────────────────────────
occ_sv <- terra::vect(
  occ_mcepb_full,
  geom  = c("longitude", "latitude"),
  crs   = "EPSG:4326"
)


occ_results <- POINTS_MULTI(
    points     = occ_sv,
    layers     = list(
      country  = AOI1,
      pa       = AOI2,
      programs = AOI3,
      potenciales   = AOI4,
      wdpa     = AOI5,
      kba      = AOI6
    ),
    extra_cols = NULL   # add column names here to carry through to spp_pa_df
  )

oc_sum<-occ_results$richness_summary

#Join ecological data for each species
rsum_enriched_occ <- enrich_richness_summary(
  rsum   = oc_sum,
  spp_db = occ_mcepb_full,
  name_col = "scientific_name"
)


occ_metrics <- compute_metrics(rsum_enriched_occ)

occ_metrics_save <- occ_metrics |>
  dplyr::select(-any_of(list_cols),-any_of("range_area_km2"))

arrow::write_parquet(
  occ_metrics_save,
  "Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_AOI_v2.parquet"
)

cat("Occ metrics saved:", nrow(occ_metrics_save), "rows,", ncol(occ_metrics_save), "cols\n")
cat("Columns:\n"); print(names(occ_metrics_save))

