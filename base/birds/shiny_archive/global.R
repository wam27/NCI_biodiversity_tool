library(tidyverse)
library(sf)
library(rnaturalearth)
library(leaflet)
library(plotly)
library(viridis)
library(janitor)

#-------------------------------------------------
# Disable s2 (safer for legacy shapefiles)
#-------------------------------------------------

sf::sf_use_s2(FALSE)

#-------------------------------------------------
# LOAD RANGE DATA
#-------------------------------------------------

BIRD_ranges <- read.csv(
  "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/master_bird_ranges_3473.csv",
  fileEncoding = "latin1"
) |>
  clean_names() |>
  rename(
    iucn = category
  ) |>
  mutate(
    population_trend = if_else(is.na(population_trend), "Unknown", population_trend)
  )

#-------------------------------------------------
# LOAD OCCURRENCE DATA
#-------------------------------------------------

BIRD_occur <- read.csv(
  "Docs/Report_supp/Birds/occ_NCI_ENM_2277.csv",
  fileEncoding = "latin1"
) |>
  rename(
    family_iucn = family,
    iucn = X2024.IUCN.Red.List.category
  ) |>
  clean_names() |>
  mutate(
    population_trend = if_else(is.na(population_trend), "Unknown", population_trend)
  )

#-------------------------------------------------
# STANDARDIZE DATASETS
#-------------------------------------------------

common_cols <- intersect(names(BIRD_ranges), names(BIRD_occur))

BIRD_ranges <- BIRD_ranges |> select(all_of(common_cols))
BIRD_occur  <- BIRD_occur  |> select(all_of(common_cols))

# Store datasets for easy switching
bird_data_sources <- list(
  range = BIRD_ranges,
  occ   = BIRD_occur
)

#-------------------------------------------------
# LOAD PROTECTED AREAS
#-------------------------------------------------

pa_sf <- st_read(
  "Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp",
  quiet = TRUE
) |>
  clean_names()

# Fix geometry
pa_sf <- st_make_valid(pa_sf)
pa_sf <- pa_sf[!st_is_empty(pa_sf), ]

# Reduce geometry weight (faster leaflet)
pa_sf <- pa_sf |>
  st_transform(3857) |>
  st_simplify(dTolerance = 1000) |>
  st_transform(4326)

# Unique ID
pa_sf$ca_id <- seq_len(nrow(pa_sf))

#-------------------------------------------------
# COUNTRY BOUNDARIES
#-------------------------------------------------

countries <- ne_countries(
  scale = "medium",
  returnclass = "sf"
)

countries_sa <- countries |>
  filter(admin %in% c("Colombia","Ecuador","Peru","Bolivia","Mexico"))

#-------------------------------------------------
# GLOBAL PA RICHNESS LIMITS
# (used for consistent map scales)
#-------------------------------------------------

range_richness <- BIRD_ranges |>
  distinct(ca_id, sci_name) |>
  count(ca_id)

occ_richness <- BIRD_occur |>
  distinct(ca_id, sci_name) |>
  count(ca_id)

richness_min <- min(c(range_richness$n, occ_richness$n), na.rm = TRUE)
richness_max <- max(c(range_richness$n, occ_richness$n), na.rm = TRUE)