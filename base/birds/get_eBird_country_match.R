#-------------------------
# LOAD PACKAGES
#-------------------------
library(auk)
library(dplyr)
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)

#-------------------------
# SET WORKING DIRECTORY
#-------------------------
setwd("D:/Projects2026/NCI_2026/")

#-------------------------
# PATH TO FULL EBD FILE
#-------------------------
ebd_file <- "Data/Occurrences/eBird/ebd_relOct-2025/ebd_relOct-2025.txt"

#-------------------------
# DEFINE COUNTRIES
#-------------------------
countries <- c("Mexico", "Colombia", "Ecuador", "Peru", "Bolivia")

#-------------------------
# OUTPUT DIRECTORIES
#-------------------------
dir.create("Data/Occurrences/eBird/mecpb_occ/bbox_pass",   showWarnings = FALSE, recursive = TRUE)
dir.create("Data/Occurrences/eBird/mecpb_occ/all_occ",     showWarnings = FALSE, recursive = TRUE)
dir.create("Data/Occurrences/eBird/mecpb_occ/final",       showWarnings = FALSE, recursive = TRUE)

#-------------------------
# GET COUNTRY POLYGONS & BBOXES
#-------------------------
country_sf <- ne_countries(scale = "medium", returnclass = "sf") |>
  filter(name %in% "Colombia" | admin %in% "Colombia")

get_bbox <- function(ctry_name) {
  poly <- country_sf |> filter(name == ctry_name | admin == ctry_name)
  bb   <- st_bbox(poly)
  # auk_bbox expects: c(lng_min, lat_min, lng_max, lat_max)
  as.numeric(bb[c("xmin", "ymin", "xmax", "ymax")])
}

countries_vect <- vect("Data/CountryBoundaries/MCEPB.gpkg")

#--------------------------------------------------------------
# STEP 1: For each country, use bbox filter to identify species
#         present in that country's extent
#--------------------------------------------------------------
species_by_country <- list()

for (i in 1:length(countries_vect)) {
  
  message("=== Processing country: ", countries_vect$COUNTRY[i], " ===")
  
  bbox_file <- paste0("Data/Occurrences/eBird/mecpb_occ/bbox_pass/ebd_bbox_", countries_vect$COUNTRY[i], ".txt")
  bb      <- ext(countries_vect[i])
  bbox <-  as.numeric(list(xmin(bb),
               xmax(bb),
               ymin(bb),
               ymax(bb)
  ))
  
  message("  Bounding box: ", paste(round(bbox, 2), collapse = ", "))
  
  # --- Filter by bbox + complete checklists ---
  ebd_bbox <- auk_ebd(ebd_file) |>
    auk_bbox(bbox) |>
    auk_complete()
  
  auk_filter(ebd_bbox, file = bbox_file, overwrite = TRUE)
  
  # --- Read filtered data and extract unique species ---
  df_bbox <- read_ebd(bbox_file)
  
  species_in_extent <- unique(df_bbox$scientific_name)
  species_by_country[[countries_vect$COUNTRY[i]]] <- species_in_extent
  
  message("  Species found in bbox: ", length(species_in_extent))
}


#--------------------------------------------------------------
# STEP 2: For each country's species list, pull ALL occurrences
#         (no bbox restriction) from the full EBD
#--------------------------------------------------------------
all_occ_by_country <- list()

for (ctry in countries) {
  
  message("=== Fetching all occurrences for: ", ctry, " ===")
  
  spp       <- species_by_country[[ctry]]
  all_file  <- paste0("Data/Occurrences/eBird/mecpb_occ/all_occ/ebd_all_", ctry, ".txt")
  
  # auk_species accepts a vector of scientific names
  ebd_all <- auk_ebd(ebd_file) |>
    auk_species(spp) |>
    auk_complete()
  
  auk_filter(ebd_all, file = all_file, overwrite = TRUE)
  
  df_all <- read_ebd(all_file)
  all_occ_by_country[[ctry]] <- df_all
  
  message("  Total records: ", nrow(df_all),
          " | Species: ", n_distinct(df_all$scientific_name))
}

#--------------------------------------------------------------
# STEP 3: Spatial overlap — keep only species whose occurrences
#         actually fall within each country's true boundary
#--------------------------------------------------------------
final_species_by_country <- list()

for (ctry in countries) {
  
  message("=== Spatial overlap for: ", ctry, " ===")
  
  df    <- all_occ_by_country[[ctry]]
  poly  <- country_sf |> filter(name == ctry | admin == ctry) |> st_union()
  
  # Convert occurrences to sf points (WGS84)
  pts <- df |>
    filter(!is.na(longitude) & !is.na(latitude)) |>
    st_as_sf(coords = c("longitude", "latitude"), crs = 4326)
  
  # Spatial intersection
  pts_in <- st_join(pts, st_sf(geometry = poly), join = st_within, left = FALSE)
  
  species_confirmed <- unique(pts_in$scientific_name)
  final_species_by_country[[ctry]] <- species_confirmed
  
  message("  Species confirmed inside ", ctry, " boundaries: ", length(species_confirmed))
  
  # Save final species list
  write.csv(
    data.frame(scientific_name = species_confirmed, country = ctry),
    file = paste0("Data/Occurrences/eBird/mecpb_occ/final/species_", ctry, ".csv"),
    row.names = FALSE
  )
  
  # Save full occurrence dataframe for confirmed species
  df_final <- df |> filter(scientific_name %in% species_confirmed)
  saveRDS(
    df_final,
    file = paste0("Data/Occurrences/eBird/mecpb_occ/final/occurrences_", ctry, ".rds")
  )
}

#--------------------------------------------------------------
# SUMMARY
#--------------------------------------------------------------
message("\n========== SUMMARY ==========")
for (ctry in countries) {
  message(ctry, ": ", length(final_species_by_country[[ctry]]), " species confirmed")
}

# Combined species × country table
summary_df <- bind_rows(
  lapply(names(final_species_by_country), function(ctry) {
    data.frame(
      country         = ctry,
      scientific_name = final_species_by_country[[ctry]],
      stringsAsFactors = FALSE
    )
  })
)

write.csv(
  summary_df,
  "Data/Occurrences/eBird/mecpb_occ/final/all_countries_species_summary.csv",
  row.names = FALSE
)

message("Done. Summary saved to final/all_countries_species_summary.csv")