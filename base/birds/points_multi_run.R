library(terra)
library(data.table)
library(stringr)

source("Scripts/Git/NCI_biodiversity_tool/base//birds/points_multi.R")

#-------------------------
# SET WORKING DIRECTORY
#-------------------------
setwd("D:/Projects2026/NCI_2026/")

# Normalize SpatVector names to lowercase ASCII
normalize_sv_names <- function(sv) {
  names(sv) <- stringi::stri_trans_general(names(sv), "Latin-ASCII") |>
    tolower() |>
    trimws()
  sv
}

countries_sv <- vect("Data/CountryBoundaries/MCEPB.gpkg")                                    # Area of Interest (any polygon where richness needs to be estimated)                                    
countries_sv <- buffer(countries_sv, width = 1000)                                                    # Buffer if required
pa_sv <- vect("Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp")
mosaics_sv <- vect("Data/Protected_Areas/Programas/Mosaicos/Mosaicos.shp")
supermosaics_sv <- vect("Data/Protected_Areas/Programas/Supermosaicos/Supermosaicos.shp")
acus_nac_sv <- vect("Data/Protected_Areas/ACUS_Nacional/ACUS_Nacional_20251231.shp") 
acus_sub_sv <- vect("Data/Protected_Areas/ACUS_Subnacional/ACUS_Subnacional_20251231.shp")
potenciales_sv <- vect("Data/Protected_Areas/Potenciales/Potenciales_2026_2030.shp")

countries_sv <- normalize_sv_names(countries_sv)
pa_sv        <- normalize_sv_names(pa_sv)
mosaics_sv   <- normalize_sv_names(mosaics_sv)
supermosaics_sv <- normalize_sv_names(supermosaics_sv)
acus_nac_sv  <- normalize_sv_names(acus_nac_sv)
acus_sub_sv  <- normalize_sv_names(acus_sub_sv)
potenciales_sv <- normalize_sv_names(potenciales_sv)

occ_mcepb_full<-fread("Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_Master_full.csv")
occ_mcepb_full<-occ_mcepb_full%>%
  select(-family)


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
  layers     = list(
    country     = countries_sv,
    pa          = pa_sv,
    mosaic      = mosaics_sv,
    supermosaic = supermosaics_sv,
    acus_nal    = acus_nac_sv,
    acus_subnal = acus_sub_sv,
    potenciales = potenciales_sv
  ),
  id_fields <- list(
    country     = "COUNTRY",     # column in countries_sv that identifies each polygon
    pa          = "Nombre_1",
    mosaic      = "Nombre",
    supermosaic = "Nombre",
    acus_nal    = "Desig",
    acus_subnal = "Desig",
    potenciales = "Nombre"
  ),
  extra_cols = c(
    "family", "family_english_name", "iucn", "iucn_group",
    "endemic", "population_trend", #"range_area_km2",
    "comm_name"#, "order"#, "season"
  )
)

full_occ<-results$all_spp_pa   
full_occ <- full_occ |>
  mutate(across(where(is.list), ~ sapply(., function(x) paste(x, collapse = "; ")))) |>
  mutate(across(where(is.character), ~ str_replace_all(.x, "\n|\r", " "))) # remove any newlines

fwrite(
  full_occ,
  "Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_AOI.csv",
  bom = TRUE
)
