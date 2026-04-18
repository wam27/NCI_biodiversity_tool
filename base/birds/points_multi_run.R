library(terra)
library(data.table)
library(stringr)
library(dplyr)


#-------------------------
# SET WORKING DIRECTORY
#-------------------------
setwd("Z:/NCI_2026")

source("Scripts/Git/NCI_biodiversity_tool/base//birds/points_multi.R")

AOI1 <- vect("Data/CountryBoundaries/MCEPB.gpkg")                                    # Area of Interest (any polygon where richness needs to be estimated)                                    
AOI2 <- vect("Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp")
AOI3 <- vect("Data/Protected_Areas/Programas/Programas.gpkg")
AOI4 <- vect("Data/Protected_Areas/Potenciales/Potenciales_2026_2030.shp")
AOI5 <- vect("Data/Protected_Areas/WDPA/WDPA_MCEPB.shp")
AOI6 <- vect("Data/Protected_Areas/KBAsGlobal_2025_September_02/KBAsMCEPB_2025.shp")


AOI1$ca_id   <- seq_len(nrow(AOI1))
AOI2$ca_id   <- seq_len(nrow(AOI2))
AOI3$ca_id   <- seq_len(nrow(AOI3))
AOI4$ca_id   <- seq_len(nrow(AOI4))
AOI5$ca_id   <- seq_len(nrow(AOI5))
AOI6$ca_id   <- seq_len(nrow(AOI6))


occ_mcepb_full<-fread("Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_Master_full.csv")
occ_mcepb_full<-occ_mcepb_full%>%
  select(-family)%>%
  mutate(range_area_km2=NA_real_)



# ── Preprocess occ_mcepb_full before converting to SpatVector ────────────────
occ_clean <- occ_mcepb_full |>
  janitor::clean_names() |>
  dplyr::rename(
    iucn             = category
    # range_area_km2   = RR         # or whichever column holds range size
  ) |>
  dplyr::mutate(
    endemic          = as.logical(endemic),
    population_trend = dplyr::if_else(is.na(population_trend), "Unknown", population_trend),
    iucn_group = dplyr::case_when(
      iucn %in% c("CR","EN","VU") ~ "Threatened",
      iucn == "NT"                ~ "Near Threatened",
      iucn == "LC"                ~ "Least Concern",
      iucn == "DD"                ~ "Data Deficient",
      TRUE                        ~ NA_character_
    )
  )

# ── Convert to SpatVector ─────────────────────────────────────────────────────
occ_sv <- terra::vect(
  occ_clean,
  geom  = c("longitude", "latitude"),
  crs   = "EPSG:4326"
)

# ── Run intersection ──────────────────────────────────────────────────────────
results <- POINTS_MULTI(
  points     = occ_sv,
  #points_df  = occ_clean,
  layers     = list(
    country     = AOI1,
    pa          = AOI2,
    programs    = AOI3,
    potenciales = AOI4,
    wdpa        = AOI5,
    kba         = AOI6 
  ),
  id_fields = list(
    country     = "ca_id",     # column in countries_sv that identifies each polygon
    pa          = "ca_id",
    programs      = "ca_id",
    potenciales = "ca_id",
    wdpa        = "ca_id",
    kba         = "ca_id" 
  ),
  extra_cols = NULL
)




full_occ<-results$all_spp_pa

occ_clean2<-occ_clean%>%
  distinct(scientific_name, .keep_all = TRUE)

full_occ2<-full_occ%>%
  left_join(occ_clean2, by= 'scientific_name')



# full_occ <- full_occ |>
#   mutate(across(where(is.list), ~ sapply(., function(x) paste(x, collapse = "; ")))) |>
#   mutate(across(where(is.character), ~ str_replace_all(.x, "\n|\r", " "))) # remove any newlines

fwrite(
  full_occ2,
  "Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_AOI.csv",
  bom = TRUE
)



library(tidyr)
matrix_df <- full_occ %>%                  # presence = 1
  distinct(scientific_name, layer) %>%  # remove duplicates
  mutate(value = 1) %>%     
  pivot_wider(
    names_from = layer,
    values_from = value,
    values_fill = 0
  )

