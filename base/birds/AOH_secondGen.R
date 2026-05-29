# Simplified AOH Mapping Pipeline

###############################################################################
# Simplified_AOH_Pipeline.R
# Area of Habitat Mapping Using:
#   - BirdLife Range
#   - Forest Cover
#   - Elevation
#
# Removed:
#   - Alpha Hull generation
#   - Presence/absence modelling
#   - Nearest-neighbor interpolation
#   - Checklist filtering
#   - Validation workflow
###############################################################################

# ── Libraries ────────────────────────────────────────────────────────────────
library(terra)
library(sf)
library(dplyr)
library(leaflet)
library(rgbif)
library(stringr)
library(mapview)
library(geodata)

# ── Configuration ────────────────────────────────────────────────────────────
setwd("Z:/NCI_2026/Data/AOHs/Sample")

run_mode <- "batch"

single_species <- "Lipaugus ater"

keep.gbif <- FALSE
#forest_threshold <- 25

wgs84_crs <- "EPSG:4326"

# ── Load Geospatial Data ─────────────────────────────────────────────────────
message("Loading geospatial layers...")

land <- gadm("Brazil", level = 0,
             path = "Z:/NCI_2026/Data/AOHs/Sample/")

forest <- terra::rast("af_90m_forest2000.tif")
DEM    <- terra::rast("af_90m_dem.tif")

all_spp <- vect(
  "Z:/NCI_2026/Data/Ranges/BIRDS_HBW_Birdlife/species/BOTW_2025.gpkg",
  layer = "all_species"
)



bl_elev <- read.csv("BL_elevations2.csv",
                    stringsAsFactors = FALSE)

# ── Colour Palette ───────────────────────────────────────────────────────────
habitat_col  <- "#0d4201"
iucn_col     <- "#d6872d"
gbif_col     <- "#FF00FF"

legend_values <- c(
  "Area of Habitat",
  "BirdLife Range",
  "GBIF Points"
)

legend_cols <- c(
  "#0d4201",
  "#d6872d",
  "#FF00FF"
)

# ── Build Target List ────────────────────────────────────────────────────────
if (run_mode == "single") {
  targets <- single_species
} else {
  targets <- read.csv("targets.csv", header = TRUE)[, 1]
}

# ── Report Table ─────────────────────────────────────────────────────────────
report_table <- data.frame(
  SciName = character(),
  ForestThresh = double(),
  LowerElev = double(),
  UpperElev = double(),
  AOH = double(),
  IUCNArea = double(),
  IUCN.AOH = double(),
  IUCN.AOH.Per = double(),
  Errors = character(),
  Time = double(),
  stringsAsFactors = FALSE
)

# ── Output Directories ───────────────────────────────────────────────────────
for (d in c("Maps", "RefinedHabitats", "FinalRange", "Spp_records")) {
  dir.create(d, showWarnings = FALSE, recursive = TRUE)
}

# ─────────────────────────────────────────────────────────────────────────────
# FUNCTION: refine_habitat
# ─────────────────────────────────────────────────────────────────────────────
refine_habitat <- function(forest, DEM, range_vect,
                           elev_min, elev_max) {
  
  message("Refining habitat...")
  
  # Forest masking
  forest_masked <- terra::mask(forest, range_vect)
  
  forest_masked <- terra::crop(
    forest_masked,
    range_vect
  )
  
  forest_range <- forest_masked
  
  forest_range[forest_range <= 0] <- NA
  forest_range[forest_range > 0] <- 1
  
  message(
    paste0(
      "Applying elevation limits: ",
      elev_min, "–", elev_max, " m"
    )
  )
  
  DEM_masked <- terra::mask(DEM, range_vect)
  
  DEM_masked <- terra::crop(
    DEM_masked,
    range_vect
  )
  
  DEM_range <- DEM_masked >= elev_min &
    DEM_masked <= elev_max
  
  habitat <- forest_range * DEM_range
  
  habitat[habitat == 0] <- NA
  
  return(habitat)
}

# ══════════════════════════════════════════════════════════════════════════════
# MAIN LOOP
# ══════════════════════════════════════════════════════════════════════════════

for (i in 1:length(targets)) {
  
  has_error <- tryCatch({
    
    start_time <- Sys.time()
    
    sci_name <- as.character(targets[i])
    
    message("\n", paste(rep("═", 60), collapse = ""))
    message("Processing: ", sci_name)
    message(paste(rep("═", 60), collapse = ""))
    
    sci_name_abbrv <- paste0(
      substring(sci_name, 1, 3), "_",
      unlist(strsplit(sci_name, " "))[2]
    )
    
    report_table[i, "SciName"] <- sci_name
    
    # ── BirdLife range ────────────────────────────────────────────────────
    spp_bl <- all_spp %>%
      all_spp[all_spp$sci_name == sci_name, ]
    
    if (nrow(spp_bl) == 0) {
      stop("No BirdLife range found")
    }
    
    spp_elev <- bl_elev %>%
      filter(species == sci_name) %>%
      select(Min, Max)
    
    if (nrow(spp_elev) == 0) {
      stop("No BirdLife elevation data found")
    }
    
    # ── Save BirdLife range ───────────────────────────────────────────────
    st_write(
      st_as_sf(spp_bl),
      paste0("Spp_records/", sci_name_abbrv, "_range.shp"),
      delete_layer = TRUE,
      quiet = TRUE
    )
    
    # ══════════════════════════════════════════════════════════════════
    # GBIF POINTS
    # ══════════════════════════════════════════════════════════════════
    
    gbif_sf <- NULL
    
    if (keep.gbif) {
      
      gbif_raw <- occ_search(
        scientificName = sci_name,
        hasCoordinate = TRUE,
        limit = 5000,
        fields = c(
          "gbifID",
          "scientificName",
          "decimalLatitude",
          "decimalLongitude",
          "issues",
          "basisOfRecord",
          "year",
          "month",
          "day"
        )
      )
      
      gbif <- gbif_raw$data
      
      if (!is.null(gbif) && nrow(gbif) > 0) {
        
        gbif <- gbif %>%
          filter(!is.na(year))
        
        gbif <- gbif[
          !duplicated(gbif[, c("decimalLongitude",
                               "decimalLatitude")]), ]
        
        if (nrow(gbif) > 0) {
          
          gbif_sf <- st_as_sf(
            gbif,
            coords = c("decimalLongitude",
                       "decimalLatitude"),
            crs = wgs84_crs
          )
        }
      }
    }
    
    # ══════════════════════════════════════════════════════════════════
    # HABITAT REFINEMENT
    # ══════════════════════════════════════════════════════════════════
    
    habitat <- refine_habitat(
      forest,
      DEM,
      range_sf = st_as_sf(spp_bl),
      forest_threshold = forest_threshold,
      bl_min = spp_elev$Min,
      bl_max = spp_elev$Max
    )
    
    report_table[i, "ForestThresh"] <- habitat$ForestLimit
    report_table[i, "LowerElev"] <- habitat$DEMLimit.Min
    report_table[i, "UpperElev"] <- habitat$DEMLimit.Max
    
    habitat_refine <- habitat$HabitatRast
    
    # ── Final range = refined habitat ──────────────────────────────────
    final_range <- habitat_refine
    
    # ── Calculate AOH ──────────────────────────────────────────────────
    cell_area <- terra::cellSize(final_range,
                                 unit = "km")
    
    cell_area <- terra::mask(cell_area,
                             final_range)
    
    report_table[i, "AOH"] <- sum(values(cell_area),
                                  na.rm = TRUE)
    
    # ── Save raster ────────────────────────────────────────────────────
    terra::writeRaster(
      final_range,
      paste0("FinalRange/", sci_name_abbrv, ".tif"),
      overwrite = TRUE
    )
    
    # ── IUCN comparison ────────────────────────────────────────────────
    spp_bl_vect <- vect(spp_bl)
    
    report_table[i, "IUCNArea"] <-
      sum(terra::expanse(spp_bl_vect,
                         unit = "km"))
    
    IUCN_AOH <- terra::mask(final_range,
                            spp_bl_vect)
    
    ca <- terra::mask(
      terra::cellSize(IUCN_AOH,
                      unit = "km"),
      IUCN_AOH
    )
    
    report_table[i, "IUCN.AOH"] <-
      sum(values(ca), na.rm = TRUE)
    
    report_table[i, "IUCN.AOH.Per"] <-
      report_table[i, "IUCN.AOH"] /
      report_table[i, "AOH"] * 100
    
    # ══════════════════════════════════════════════════════════════════
    # MAPPING
    # ══════════════════════════════════════════════════════════════════
    
    message("Mapping Results...")
    
    final_range_r <- raster::raster(final_range)
    
    spp_bl_sp <- as(spp_bl, "Spatial")
    
    suppressWarnings(
      
      range_map <- leaflet() %>%
        
        addProviderTiles(providers$Esri.WorldTopoMap) %>%
        
        addRasterImage(
          final_range_r,
          colors = habitat_col,
          opacity = 1
        ) %>%
        
        addPolygons(
          data = spp_bl_sp,
          color = iucn_col,
          opacity = 1,
          weight = 3,
          fillOpacity = 0,
          group = "BirdLife Range"
        ) %>%
        
        addLayersControl(
          overlayGroups = c(
            "BirdLife Range",
            "GBIF Records"
          ),
          options = layersControlOptions(
            collapsed = FALSE
          )
        ) %>%
        
        addMiniMap(
          tiles = providers$Esri.WorldTopoMap,
          width = 150,
          height = 150
        ) %>%
        
        addLegend(
          "topright",
          colors = legend_cols,
          labels = legend_values,
          opacity = 1,
          title = sci_name
        ) %>%
        
        addScaleBar(
          options = scaleBarOptions(
            metric = TRUE,
            imperial = FALSE
          )
        )
    )
    
    # ── GBIF overlay ───────────────────────────────────────────────────
    if (keep.gbif && !is.null(gbif_sf) && nrow(gbif_sf) > 0) {
      
      gbif_sp <- as(gbif_sf, "Spatial")
      
      range_map <- range_map %>%
        addCircleMarkers(
          data = gbif_sp,
          radius = 4,
          fillColor = gbif_col,
          fillOpacity = 1,
          stroke = TRUE,
          opacity = 1,
          weight = 1,
          color = "#4d004d",
          popup = ~paste(
            "<b>Type: </b>", basisOfRecord,
            "<br><b>GBIF ID: </b>", gbifID
          ),
          group = "GBIF Records"
        )
    }
    
    # ── Save map ───────────────────────────────────────────────────────
    mapshot(
      range_map,
      file = paste0("Maps/", sci_name_abbrv, ".png"),
      remove_url = TRUE,
      remove_controls = TRUE
    )
    
    mapshot(
      range_map,
      url = paste0("Maps/", sci_name_abbrv, ".html")
    )
    
    end_time <- Sys.time()
    
    report_table[i, "Time"] <-
      as.numeric(
        difftime(end_time,
                 start_time,
                 units = "mins")
      )
    
    message(
      "  Completed in ",
      round(report_table[i, "Time"], 1),
      " minutes"
    )
    
  }, error = function(e) conditionMessage(e))
  
  if (!is.null(has_error) && has_error != 0) {
    
    report_table[i, "Errors"] <- has_error
    
    message("  ERROR: ", has_error)
  }
}

# ── Save Results ─────────────────────────────────────────────────────────────
write.csv(report_table,
          "Report_Table.csv",
          row.names = FALSE)

message("\n", paste(rep("═", 60), collapse = ""))
message("Pipeline complete. Results saved.")
message(paste(rep("═", 60), collapse = ""))
```

## Final Workflow

```text
BirdLife Range
↓
Forest Mask
↓
Elevation Mask
↓
Final Area of Habitat
```

## Conceptual Interpretation

This is now a:
  
  * habitat-refined range model
* environmentally constrained AOH
* range-based suitability model

rather than an occupancy-informed AOH.

It is particularly useful for:
  
  * poorly sampled species
* large-scale assessments
* connectivity analyses
* corridor planning
* potential habitat mapping
* sensitivity analyses
* conservation prioritization
