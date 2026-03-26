library(terra)
library(data.table)
library(stringr)
library(dplyr)


#-------------------------
# SET WORKING DIRECTORY
#-------------------------
setwd("D:/Projects2026/NCI_2026/")

source("Scripts/Git/NCI_biodiversity_tool/base//birds/points_multi.R")

countries_sv <- vect("Data/CountryBoundaries/MCEPB.gpkg")                                    # Area of Interest (any polygon where richness needs to be estimated)                                    
countries_sv <- buffer(countries_sv, width = 1000)                                                    # Buffer if required
pa_sv <- vect("Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp")
programas_sv <- vect("Data/Protected_Areas/Programas/Programas.gpkg")
potenciales_sv <- vect("Data/Protected_Areas/Potenciales/Potenciales_2026_2030.shp")
wdpa <- vect("Data/Protected_Areas/WDPA/WDPA_MCEPB.shp")


add_area <- function(sv, crs = "EPSG:6933") {
  areas <- expanse(project(sv, crs), unit = "m")
  sv$area_sqkm <- round(areas / 1e6, 2)
  sv$area_ha   <- round(areas / 1e4, 1)
  sv
}

countries_sv    <- add_area(countries_sv)
pa_sv           <- add_area(pa_sv)
programas_sv      <- add_area(programas_sv)
potenciales_sv  <- add_area(potenciales_sv)
wdpa     <- add_area(wdpa)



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
    country     = countries_sv,
    pa          = pa_sv,
    programs    = programas_sv,
    potenciales = potenciales_sv,
    wdpa= wdpa
  ),
  id_fields = list(
    country     = "COUNTRY",     # column in countries_sv that identifies each polygon
    pa          = "Nombre_1",
    programs      = "Nombre",
    potenciales = "Nombre",
    wdpa        = "NAME"
  ),
  extra_cols = NULL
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



library(tidyr)
matrix_df <- full_occ %>%                  # presence = 1
  distinct(scientific_name, layer) %>%  # remove duplicates
  mutate(value = 1) %>%     
  pivot_wider(
    names_from = layer,
    values_from = value,
    values_fill = 0
  )

