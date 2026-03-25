library(terra)
library(data.table)
library(stringr)
library(dplyr)


#-------------------------
# SET WORKING DIRECTORY
#-------------------------
setwd("D:/Projects2026/NCI_2026/")

source("Scripts/Git/NCI_biodiversity_tool/base//birds/points_multi.R")

# # Normalize SpatVector names to lowercase ASCII
# normalize_sv_names <- function(sv) {
#   names(sv) <- stringi::stri_trans_general(names(sv), "Latin-ASCII") |>
#     tolower() |>
#     trimws()
#   sv
# }




countries_sv <- vect("Data/CountryBoundaries/MCEPB.gpkg")                                    # Area of Interest (any polygon where richness needs to be estimated)                                    
countries_sv <- buffer(countries_sv, width = 1000)                                                    # Buffer if required
pa_sv <- vect("Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp")
programas_sv <- vect("Data/Protected_Areas/Programas/Programas.shp")
#acus_nac_sv <- vect("Data/Protected_Areas/ACUS_Nacional/ACUS_Nacional_20251231.shp") 
#acus_sub_sv <- vect("Data/Protected_Areas/ACUS_Subnacional/ACUS_Subnacional_20251231.shp")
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


# countries_sv <- normalize_sv_names(countries_sv)
# pa_sv        <- normalize_sv_names(pa_sv)
# programas_sv <- normalize_sv_names(programas_sv)
# #acus_nac_sv  <- normalize_sv_names(acus_nac_sv)
# #acus_sub_sv  <- normalize_sv_names(acus_sub_sv)
# potenciales_sv <- normalize_sv_names(potenciales_sv)
# wdpa <- normalize_sv_names(wdpa)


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
    #acus_nal    = acus_nac_sv,
    #acus_subnal = acus_sub_sv,
    potenciales = potenciales_sv,
    wdpa= wdpa
  ),
  id_fields = list(
    country     = "COUNTRY",     # column in countries_sv that identifies each polygon
    pa          = "Nombre_1",
    programs      = "Nombre",
    #acus_nal    = "Desig",
    #acus_subnal = "Desig",
    potenciales = "Nombre",
    wdpa        = "NAME"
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


library(tidyr)
matrix_df <- full_occ %>%                  # presence = 1
  distinct(scientific_name, layer) %>%  # remove duplicates
  mutate(value = 1) %>%     
  pivot_wider(
    names_from = layer,
    values_from = value,
    values_fill = 0
  )

