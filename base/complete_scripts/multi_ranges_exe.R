
setwd("Z:/NCI_2026")
require(stringr)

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

ranges_n <- ranges[
  ranges$origin == 1 &
    ranges$presence == 1 &
    ranges$seasonal <= 3,
]



layers <- list(
  country     = AOI1,
  pa          = AOI2,
  programs    = AOI3,
  potenciales = AOI4,
  wdpa        = AOI5,
  kba         = AOI6   
  
)


out <- RANGES_MULTI(ranges    = ranges_n,
                    spp_name  = ranges$sci_name,
                    layers    = layers)

# # Access results:
summ<-out$summary                          # quick overview table
cr<-out$by_layer$country$richness       # SpatVector: countries with richness column
par<-out$by_layer$pa$spp_pa_df            # long table: species x PA
mr<-out$by_layer$mosaic$aoi_ranges       # ranges touching any mosaic
full<-out$all_spp_pa                       # all layers combined in one long table

rsum<-out$richness_summary

HBW_ALL_MCEPB_FULL3<-read.csv("Data/Lists/List of Birds/HBW_AVILIST_MCEPB_3473.csv")

fam<-read.csv("Data/Lists/List of Birds/family_eng_names.csv")


HBW_ALL_MCEPB_FULL3<-HBW_ALL_MCEPB_FULL3%>%
  left_join(fam%>%
              distinct(sci_name, .keep_all = TRUE), 
            by= 'sci_name')

names(HBW_ALL_MCEPB_FULL3) <- tolower(names(HBW_ALL_MCEPB_FULL3))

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
  

#Save csv
readr::write_csv(
  metrics,
  "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/master_bird_ranges_3473_v3.csv"
)


#____________________________________________________
# POINTS 
#____________________________________________________

occ_mcepb_full<-fread("Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_Master_full.csv")
occ_mcepb_full<-occ_mcepb_full%>%
  mutate(range_area_km2=NA_real_)

names(occ_mcepb_full) <- tolower(names(occ_mcepb_full))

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
      potenc   = AOI4,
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


occ_metrics <- 
  
  
  (rsum_enriched_occ)



