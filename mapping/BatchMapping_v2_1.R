###############################################################################
# BatchMapping_v2.R — Area of Habitat (AOH) Mapping Pipeline
# Updated: removes deprecated packages (rgdal, rgeos, maptools, spdplyr, raster)
# Replaces with: sf, terra, and modern equivalents
# Supports: batch mode (targets.csv) AND single-species mode
###############################################################################

# ── Libraries ────────────────────────────────────────────────────────────────
#library(webshot2) 
library(terra)          # replaces raster + rgdal raster I/O
library(sf)             # replaces rgdal vector I/O, rgeos, maptools, spdplyr
library(dplyr)
library(auk)
library(leaflet)
library(lubridate)
library(alphahull)      # alpha-shape computation (still on CRAN)
library(gstat)          # nearest-neighbour interpolation
library(RColorBrewer)
library(htmltools)
library(rgbif)          # GBIF occurrence downloads
library(stringr)
library(mapview)        # mapshot for HTML/PNG export
library(units)          # explicit unit handling for st_buffer / st_segmentize
library(geodata)

# ── Configuration ────────────────────────────────────────────────────────────
# Set your working directory — all relative paths resolve from here
setwd("Z:Contributions/Stuart/Contributed Papers/Sample")

# ┌────────────────────────────────────────────────────────────────────────────┐
# │ MODE SELECTION                                                            │
# │                                                                           │
# │ Set run_mode to "single" or "batch".                                      │
# │                                                                           │
# │ SINGLE MODE:                                                              │
# │   - Set single_species to the scientific name                             │
# │   - Set single_ebd_file to the species-specific eBird extract             │
# │   - Set single_sampling_file to the GLOBAL sampling event file            │
# │     (auk filters it by country/bbox — runs once, then reuses output)     │
# │   - Set filter_country to ISO code(s), e.g. "BR" or c("BR","VE")        │
# │   - Optionally set filter_bbox to narrow further                          │
# │                                                                           │
# │ BATCH MODE:                                                               │
# │   - Reads species list from targets.csv                                   │
# │   - Requires full EBD + full sampling files set via auk_set_ebd_path()    │
# └────────────────────────────────────────────────────────────────────────────┘

run_mode <- "single"  # "single" or "batch"

# Single-species settings
single_species       <- "Lipaugus ater"
single_ebd_file      <- "ebd_bagcot1_unv_smp_relMar-2026.txt"   # species observations
single_sampling_file <- "ebd_sampling_relMar-2026.txt"           # GLOBAL sampling file (auk filters it)
single_sampling_out  <- "ebd_sampling_filtered.txt"              # filtered output (created automatically)
filter_country       <- "BR"          # ISO 2-letter code(s); use c("BR","VE") for multiple
filter_bbox          <- NULL          # optional bounding box c(xmin, ymin, xmax, ymax)
                                      # e.g. c(-50, -25, -38, -14) for SE Brazil

# Batch-mode settings (ignored in single mode)
auk_ebd_path        <- "D:/Bird Range Mapping/MapLayers/eBird_data"  # full EBD location
batch_start_index   <- 1  # which row of targets.csv to start from

# ── Pipeline Parameters ─────────────────────────────────────────────────────
validate          <- FALSE
keep.hi           <- TRUE
keep.gbif         <- FALSE
buffer            <- 1000    # alpha hull buffer in metres
non.detect.size   <- 5       # non-detection grid cell size in km
non.detect.thresh <- 25      # minimum checklists per cell for absence

# ── CRS Definitions (WKT2 — replaces deprecated proj4string) ────────────────
wgs84_crs <- "EPSG:4326"

samer_crs <- paste0(
  "+proj=aea +lat_1=-5 +lat_2=-42 +lat_0=-32 +lon_0=-60 ",
  "+x_0=0 +y_0=0 +ellps=aust_SA +datum=WGS84 +units=m +no_defs"
)

# ── Load Functions ───────────────────────────────────────────────────────────
# All helper functions are sourced from the Functions/ directory.
# They are defined below inline so the script is self-contained;
# alternatively keep them as separate files and use source().

# ─────────────────────────────────────────────────────────────────────────────
# HELPER: arc2line
# ─────────────────────────────────────────────────────────────────────────────
arc2line <- function(center, r, vector, theta, npoints = 100) {
  angles <- anglesArc(vector, theta)
  seqang <- seq(angles[1], angles[2], length = npoints)
  x <- center[1] + r * cos(seqang)
  y <- center[2] + r * sin(seqang)
  cbind(x, y)  # return matrix of coordinates (sf-compatible)
}

# ─────────────────────────────────────────────────────────────────────────────
# HELPER: ahull2lines — converts alphahull arcs to an sf LINESTRING
# ─────────────────────────────────────────────────────────────────────────────
ahull2lines_sf <- function(hull) {
  arclist <- hull$arcs
  arclist <- arclist[arclist[, "theta"] != 0, , drop = FALSE]
  arclist <- cbind(arclist, Rev = 0)
  lines_list <- list()
  
  temp.arclist <- head(arclist, 1)
  arclist <- arclist[-1, , drop = FALSE]
  
  while (nrow(arclist) > 1) {
    last <- tail(temp.arclist, 1)[, "end2"]
    if (last %in% arclist[, "end1"]) {
      ind <- which(arclist[, "end1"] == last)[1]
      temp.arclist <- rbind(temp.arclist, arclist[ind, ])
      arclist <- arclist[-ind, , drop = FALSE]
    } else if (last %in% arclist[, "end2"]) {
      ind <- which(arclist[, "end2"] == last)[1]
      end1 <- arclist[ind, "end1"]
      end2 <- arclist[ind, "end2"]
      arclist[ind, "end1"] <- end2
      arclist[ind, "end2"] <- end1
      arclist[ind, "Rev"] <- 1
      temp.arclist <- rbind(temp.arclist, arclist[ind, ])
      arclist <- arclist[-ind, , drop = FALSE]
    } else {
      temp.arclist <- rbind(temp.arclist, arclist[1, ])
      arclist <- arclist[-1, , drop = FALSE]
    }
    if (is.null(nrow(arclist))) {
      last <- tail(temp.arclist, 1)[, "end2"]
      if (last %in% arclist["end1"]) {
        temp.arclist <- rbind(temp.arclist, arclist)
      } else {
        end1 <- arclist["end1"]
        end2 <- arclist["end2"]
        arclist["end1"] <- end2
        arclist["end2"] <- end1
        arclist["Rev"] <- 1
        temp.arclist <- rbind(temp.arclist, arclist)
      }
      break
    }
  }
  arclist <- temp.arclist
  
  all_coords <- list()
  for (i in seq_len(nrow(arclist))) {
    center_i <- arclist[i, 1:2]
    radius_i <- arclist[i, 3]
    vector_i <- arclist[i, 4:5]
    theta_i  <- arclist[i, 6]
    coords_i <- arc2line(center = center_i, r = radius_i,
                         vector = vector_i, theta = theta_i)
    if (arclist[i, 9] == 1) {
      coords_i <- coords_i[nrow(coords_i):1, ]
    }
    
    if (length(all_coords) > 0) {
      last_coords <- all_coords[[length(all_coords)]]
      if (isTRUE(all.equal(coords_i[1, ], last_coords[nrow(last_coords), ]))) {
        all_coords[[length(all_coords)]] <- rbind(last_coords,
                                                   coords_i[2:nrow(coords_i), ])
      } else {
        all_coords[[length(all_coords) + 1]] <- coords_i
      }
    } else {
      all_coords[[1]] <- coords_i
    }
  }
  
  # Convert to sf linestrings
  linestrings <- lapply(all_coords, function(m) sf::st_linestring(m))
  sf::st_sfc(linestrings)
}

# ─────────────────────────────────────────────────────────────────────────────
# HELPER: lines2poly — converts sf linestrings to sf polygon
# ─────────────────────────────────────────────────────────────────────────────
lines2poly_sf <- function(lines_sfc) {
  polys <- lapply(lines_sfc, function(ln) {
    coords <- sf::st_coordinates(ln)[, 1:2, drop = FALSE]
    
    # Force exact closure: snap the last vertex to equal the first.
    # st_polygon requires identical bytes, not just approximate equality.
    coords[nrow(coords), ] <- coords[1, ]
    
    sf::st_polygon(list(coords))
  })
  sf::st_sfc(polys)
}

# ─────────────────────────────────────────────────────────────────────────────
# HELPER: ahull2 — custom alpha hull (patched from ahull.R)
# Wraps alphahull::ahull with self-intersection fixes
# ─────────────────────────────────────────────────────────────────────────────
# NOTE: This loads your custom ahull.R if present; otherwise falls back to
# the standard alphahull::ahull.  Place ahull.R in Functions/ directory.
ahull2_fn <- tryCatch(
  dget("Functions/ahull.R"),
  error = function(e) {
    message("Custom ahull.R not found; using alphahull::ahull as fallback.")
    alphahull::ahull
  }
)

# ─────────────────────────────────────────────────────────────────────────────
# FUNCTION: generate_alpha_hull
# Replaces alphahull_v4.R — fully sf/terra, no sp dependencies
# ─────────────────────────────────────────────────────────────────────────────
generate_alpha_hull <- function(
    points_sf,
    polygon_sf  = NULL,
    buffer_dist,
    proj_crs    = "+proj=utm +zone=19 +south +datum=WGS84 +units=m +no_defs",
    geo_crs     = "EPSG:4326"
) {
  message("Generating Alpha Hull...")
  
  # Ensure points are sf with geographic CRS

  if (!inherits(points_sf, "sf")) {
    stop("points_sf must be an sf object")
  }
  points_sf <- st_transform(points_sf, geo_crs)
  
  # Project to metric CRS for distance calculations
  pts_proj <- st_transform(points_sf, proj_crs)
  hull_coords <- st_coordinates(pts_proj)[, 1:2]
  
  # Median pairwise distance → alpha
  pair_dist <- as.matrix(dist(hull_coords))
  diag(pair_dist) <- NA
  alpha <- median(pair_dist, na.rm = TRUE)
  
  # Incorporate BirdLife polygon vertices if provided
  if (!is.null(polygon_sf) && nrow(polygon_sf) > 0) {
    poly_proj <- st_transform(polygon_sf, proj_crs)
    
    # Densify boundary so vertex spacing ≈ alpha/4
    poly_proj <- st_segmentize(poly_proj,
                               dfMaxLength = set_units(alpha / 4, "m"))
    
    # Cast to POINTs to get a clean 2-column coordinate matrix
    # (avoids X, Y, L1, L2, L3 columns from POLYGON/MULTIPOLYGON)
    poly_pts    <- suppressWarnings(st_cast(poly_proj, "POINT"))
    poly_coords <- st_coordinates(poly_pts)
    poly_coords <- poly_coords[, 1:2, drop = FALSE]
    storage.mode(poly_coords) <- "double"
    colnames(poly_coords) <- colnames(hull_coords)
    
    hull_coords <- rbind(hull_coords, poly_coords)
    
    if (is.na(alpha)) {
      pair_dist <- as.matrix(dist(hull_coords))
      diag(pair_dist) <- NA
      alpha <- median(pair_dist, na.rm = TRUE)
    }
    
    # Fill polygon interior with grid points
    poly_union <- st_union(poly_proj)
    grid <- st_make_grid(poly_proj, cellsize = alpha / 2, what = "centers")
    inside <- st_intersects(grid, poly_union, sparse = FALSE)[, 1]
    grid <- grid[inside]
    
    if (length(grid) > 0) {
      grid_coords <- st_coordinates(grid)
      grid_coords <- grid_coords[, 1:2, drop = FALSE]
      storage.mode(grid_coords) <- "double"
      colnames(grid_coords) <- colnames(hull_coords)
      hull_coords <- rbind(hull_coords, grid_coords)
    }
  }
  
  # Deduplicate and round to ~1m precision
  hull_df <- as.data.frame(hull_coords)
  colnames(hull_df) <- c("x", "y")
  hull_df$x <- round(hull_df$x, 3)
  hull_df$y <- round(hull_df$y, 3)
  hull_df <- hull_df[!duplicated(hull_df), ]
  hull_mat <- as.matrix(hull_df)
  
  if (nrow(hull_mat) < 3) {
    stop("Not enough unique points to create alpha hull (need >= 3)")
  }
  
  # Handle potential duplicate errors with jitter
  tryCatch(
    ahull(x = hull_mat[, 1], y = hull_mat[, 2], alpha = alpha),
    error = function(e) {
      if (grepl("duplicate", e$message, ignore.case = TRUE)) {
        message("Adding tiny jitter to resolve duplicates...")
        hull_mat[, 1] <<- jitter(hull_mat[, 1], amount = 1)
        hull_mat[, 2] <<- jitter(hull_mat[, 2], amount = 1)
      }
    }
  )
  
  # Create alpha hull
  a_hull <- tryCatch(
    ahull2_fn(x = hull_mat[, 1], y = hull_mat[, 2], alpha = alpha),
    error = function(e) {
      message("Custom ahull failed, trying standard ahull...")
      ahull(x = hull_mat[, 1], y = hull_mat[, 2], alpha = alpha)
    }
  )
  
  # Convert to sf polygon
  ah_lines <- ahull2lines_sf(a_hull)
  ah_poly_sfc <- lines2poly_sf(ah_lines)
  ah_poly_sf <- st_sf(geometry = ah_poly_sfc, crs = st_crs(proj_crs))
  
  # Buffer
  ah_buffered <- st_buffer(ah_poly_sf, dist = buffer_dist)
  
  # Union all polygon parts
  ah_buffered <- st_union(ah_buffered)
  ah_buffered <- st_sf(geometry = st_sfc(ah_buffered), crs = st_crs(proj_crs))
  
  # Transform back to geographic CRS
  ah_geo <- st_transform(ah_buffered, geo_crs)
  
  return(list(hull = ah_geo, alpha = alpha))
}

# ─────────────────────────────────────────────────────────────────────────────
# FUNCTION: refine_habitat
# Replaces refineHabitat_v2.R — fully terra-based
# ─────────────────────────────────────────────────────────────────────────────
refine_habitat <- function(forest, DEM, presences_sf, hull_sf,
                           bl_min = NULL, bl_max = NULL) {
  message("Refining Forest Cover...")
  
  # Convert hull to terra vect for masking
  hull_vect <- vect(hull_sf)
  
  # Extract forest cover at presence points
  pres_vect <- vect(presences_sf)
  presences_sf$forest_cover <- terra::extract(forest, pres_vect)[, 2]
  
  # Filter post-2000 records with valid forest cover
  sp_forest <- presences_sf %>%
    filter(year > 1999) %>%
    pull(forest_cover)
  sp_forest <- sp_forest[!is.na(sp_forest)]
  sp_forest <- sp_forest[sp_forest > 0]
  threshold <- unname(quantile(sp_forest, probs = 0.25))
  
  # Reclassify forest
  forest_rcl <- matrix(c(0, threshold, NA,
                          threshold, 100, 1),
                        ncol = 3, byrow = TRUE)
  forest_masked <- terra::mask(forest, hull_vect)
  forest_masked <- terra::crop(forest_masked, hull_vect)
  forest_range <- terra::classify(forest_masked, forest_rcl, right = FALSE)
  
  message("Refining Elevation...")
  
  # Extract elevation at presence points
  presences_sf$elevation <- terra::extract(DEM, pres_vect)[, 2]
  sp_DEM <- presences_sf$elevation[!is.na(presences_sf$elevation)]
  DEM_limits <- unname(quantile(sp_DEM, probs = c(0.01, 0.99)))
  
  if (!is.null(bl_min) && !is.null(bl_max)) {
    DEM_min <- min(c(DEM_limits[1], bl_min))
    DEM_max <- max(c(DEM_limits[2], bl_max))
  } else {
    DEM_min <- DEM_limits[1]
    DEM_max <- DEM_limits[2]
  }
  
  dem_global <- terra::global(DEM, fun = "range", na.rm = TRUE)
  DEM_rcl <- matrix(c(dem_global[1, 1], DEM_min, NA,
                       DEM_min, DEM_max, 1,
                       DEM_max, dem_global[1, 2], NA),
                     ncol = 3, byrow = TRUE)
  DEM_masked <- terra::mask(DEM, hull_vect)
  DEM_masked <- terra::crop(DEM_masked, hull_vect)
  DEM_range <- terra::classify(DEM_masked, DEM_rcl, right = FALSE)
  
  # Align extents if needed
  if (!compareGeom(DEM_range, forest_range, stopOnError = FALSE)) {
    DEM_range <- terra::resample(DEM_range, forest_range)
  }
  
  habitat_refine <- terra::mask(forest_range, DEM_range)
  
  list(
    Presences    = presences_sf,
    ForestLimit  = threshold,
    ForestRast   = forest_range,
    DEMLimit.Min = DEM_min,
    DEMLimit.Max = DEM_max,
    DEMRast      = DEM_range,
    HabitatRast  = habitat_refine
  )
}

# ─────────────────────────────────────────────────────────────────────────────
# FUNCTION: presence_absence
# Replaces presAbs.R — fully sf/terra, fixes global variable bug
# ─────────────────────────────────────────────────────────────────────────────
presence_absence <- function(checklists_sf, presences_sf, hull_sf,
                             habitat, distance, threshold,
                             proj_crs = samer_crs,
                             geo_crs  = "EPSG:4326") {
  
  # Clip checklists to hull
  checklists_in <- st_intersection(checklists_sf, hull_sf)
  
  # Extract habitat values at checklist locations
  check_vect <- vect(checklists_in)
  hab_proj <- terra::project(habitat, proj_crs)
  buf_size <- mean(res(hab_proj))
  
  hab_vals <- terra::extract(habitat, check_vect, buffer = buf_size)
  hab_count <- hab_vals %>%
    group_by(ID) %>%
    summarise(n_hab = sum(!is.na(.data[[names(hab_vals)[2]]]))) %>%
    pull(n_hab)
  
  checklists_in$habitat_n <- hab_count
  checklists_in <- checklists_in %>% filter(habitat_n > 0)
  
  # Build effort raster at coarser resolution
  effort <- terra::rast(habitat)
  res(effort) <- res(habitat) * distance
  terra::crs(effort) <- terra::crs(habitat)
  
  check_vect2 <- vect(checklists_in)
  cells <- terra::cellFromXY(effort, terra::crds(check_vect2))
  tab <- table(cells)
  effort[as.numeric(names(tab))] <- as.numeric(tab)
  effort[effort < threshold] <- NA
  
  # Remove cells with presences
  pres_vect <- vect(presences_sf)
  pres_cells <- terra::cellFromXY(effort, terra::crds(pres_vect))
  pres_cells <- pres_cells[!is.na(pres_cells)]
  pres_abs_rast <- effort
  if (length(pres_cells) > 0) {
    pres_abs_rast[pres_cells] <- NA
  }
  non_detection <- pres_abs_rast
  
  # Identify absence cells
  check_cells <- terra::cellFromXY(pres_abs_rast, terra::crds(check_vect2))
  check_vals <- pres_abs_rast[check_cells]
  abs_cells <- check_cells[!is.na(check_vals[, 1])]
  abs_cells <- unique(abs_cells)
  pres_abs_rast[abs_cells] <- 0
  
  # Extract absence points
  abs_xy <- terra::xyFromCell(pres_abs_rast, which(!is.na(values(pres_abs_rast)) & values(pres_abs_rast) == 0))
  
  # Build combined presence/absence sf
  pres_coords <- st_coordinates(presences_sf)
  
  if (nrow(abs_xy) > 0) {
    nn_df <- data.frame(
      Long     = c(abs_xy[, 1], pres_coords[, 1]),
      Lat      = c(abs_xy[, 2], pres_coords[, 2]),
      Presence = c(rep(0, nrow(abs_xy)), rep(1, nrow(pres_coords)))
    )
  } else {
    nn_df <- data.frame(
      Long     = pres_coords[, 1],
      Lat      = pres_coords[, 2],
      Presence = rep(1, nrow(pres_coords))
    )
  }
  
  # Remove duplicate absence points that overlap with presences
  nn_df <- nn_df[!duplicated(nn_df[, 1:2], fromLast = TRUE), ]
  nn_sf <- st_as_sf(nn_df, coords = c("Long", "Lat"), crs = geo_crs)
  nn_sf$Presence <- nn_df$Presence  # preserve after st_as_sf
  
  list(Points = nn_sf, NonDetection = non_detection)
}

# ─────────────────────────────────────────────────────────────────────────────
# FUNCTION: nn_interpolate
# Replaces nnInterpolate.R — fixes the global variable bug
# ─────────────────────────────────────────────────────────────────────────────
nn_interpolate <- function(points_sf, extent_rast, geo_crs = "EPSG:4326") {
  require(gstat)
  
  nn_rcl <- matrix(c(0, 0.5, NA,
                      0.5, 1, 1),
                    ncol = 3, byrow = TRUE)
  
  # Create blank raster matching extent/resolution
  blank <- terra::rast(extent_rast)
  terra::crs(blank) <- terra::crs(extent_rast)
  
  message("Running Nearest Neighbor interpolation...")
  
  # gstat still works with sp objects, so convert temporarily
  pts_sp <- as(points_sf, "Spatial")
  gs <- gstat(formula = Presence ~ 1, locations = pts_sp, nmax = 1)
  
  # Interpolate onto a raster::raster for compatibility with gstat
  blank_r <- raster::raster(blank)
  nn_r <- raster::interpolate(blank_r, gs)
  
  # Convert back to terra and reclassify
  nn <- terra::rast(nn_r)
  nn_rc <- terra::classify(nn, nn_rcl, right = FALSE)
  
  nn_rc
}

# ── Load Geospatial Data ─────────────────────────────────────────────────────
message("Loading geospatial layers...")

land    <- st_as_sf(gadm("Brazil", level = 0, path = "Z:/NCI_2026/Data/AOHs/Sample/"))
#land    <- st_read("Amer_land.shp", quiet = TRUE)
forest  <- terra::rast("af_1km_forest2000.tif")
DEM     <- terra::rast("af_1km_dem.tif")
#all_spp <- st_read("Amer_spp2.shp", quiet = TRUE)
all_spp <- st_read(
  "BOTW_2025.gpkg",
  layer = "all_species"
)


bl_elev <- read.csv("BL_elevations2.csv", stringsAsFactors = FALSE)

# ── Colour Palette ───────────────────────────────────────────────────────────
hab_refine_col <- "#808080"
hab_final_col  <- "#0d4201"
hull_col       <- "#000000"
iucn_col       <- "#d6872d"
alpha_col      <- "#6CD4FF"

legend_values <- c("Presence Points", "Area of Habitat",
                   "Possible Area of Habitat", "BirdLife Range",
                   "Alpha Hull", "Historical/Incidental", "GBIF Points")
legend_cols   <- c("#a9eb75", "#0d4201", "#808080", "#d6872d",
                   "#6CD4FF", "#414141", "#FF00FF")

# ── Build Target List ────────────────────────────────────────────────────────
if (run_mode == "single") {
  targets <- single_species
} else {
  targets <- read.csv("targets.csv", header = TRUE)[, 1]
}

# ── Report Tables ────────────────────────────────────────────────────────────
report_table <- data.frame(
  SciName = character(), TotalPresences = double(),
  ForestThresh = double(), LowerElev = double(), UpperElev = double(),
  AOH = double(), PAOH = double(), TotalAOH = double(),
  IUCNArea = double(), IUCN.AOH = double(), IUCN.AOH.Per = double(),
  IUCN.PAOH = double(), IUCN.PAOH.Per = double(),
  IUCN.TAOH = double(), IUCN.TAOH.Per = double(),
  Errors = character(), Time = double(),
  stringsAsFactors = FALSE
)

valid_table <- data.frame(
  SciName = character(), Train.Total = double(),
  ForestThresh = double(), LowerElev = double(), UpperElev = double(),
  AOH = double(), AOH.Change = double(),
  PAOH = double(), PAOH.Change = double(),
  TotalAOH = double(), TotalAOH.Change = double(),
  IUCN.AOH = double(), IUCN.AOH.Change = double(),
  IUCN.PAOH = double(), IUCN.PAOH.Change = double(),
  IUCN.TAOH = double(), IUCN.TAOH.Change = double(),
  Valid.Total = double(),
  Valid.AOH.Num = double(), Valid.AOH.Per = double(),
  Valid.PAOH.Num = double(), Valid.PAOH.Per = double(),
  Valid.Hull.Num = double(), Valid.Hull.Per = double(),
  Valid.Miss.Num = double(), Valid.Miss.Per = double(),
  stringsAsFactors = FALSE
)

# ── Load Checklists (effort / sampling data) ─────────────────────────────────
message("Loading checklist / sampling data...")

forest_ext <- ext(forest)
bbox <- c(forest_ext$xmin, forest_ext$ymin, forest_ext$xmax, forest_ext$ymax)

if (run_mode == "single") {
  # ── Single-species: filter the GLOBAL sampling file with auk ──
  # auk uses AWK to stream the file line-by-line — never loads it into memory.
  # The filtered output is written to single_sampling_out (~100x smaller).
  
  if (!file.exists(single_sampling_file)) {
    stop("Sampling file not found: ", single_sampling_file)
  }
  
  # Only re-filter if the output doesn't already exist (skip on re-runs)
  if (!file.exists(single_sampling_out)) {
    message("Filtering global sampling file by country: ", 
            paste(filter_country, collapse = ", "))
    message("This runs once and may take 20-60 min depending on disk speed...")
    
    sed_handle <- auk_sampling(single_sampling_file)
    
    # Build filter chain
    sed_filtered <- sed_handle %>%
      auk_country(filter_country) %>%
      auk_complete()
    
    # Optionally add bounding box
    if (!is.null(filter_bbox)) {
      sed_filtered <- sed_filtered %>% auk_bbox(filter_bbox)
    }
    
    # Execute — writes filtered rows to disk via AWK
    auk_filter(sed_filtered, file = single_sampling_out, overwrite = TRUE)
    message("Filtered sampling file saved to: ", single_sampling_out)
  } else {
    message("Using previously filtered sampling file: ", single_sampling_out)
  }
  
  # Now read the small filtered file
  checklists <- read_sampling(single_sampling_out)
  
  checklists <- checklists %>%
    filter(!(protocol_name == "Traveling" &
               (duration_minutes > 180 | effort_distance_km > 3)),
           !(protocol_name == "Historical" &
               (effort_distance_km > 3)))
  
  checklists <- st_as_sf(checklists,
                          coords = c("longitude", "latitude"),
                          crs = wgs84_crs)
  
} else {
  # ── Batch mode: use auk to filter the full sampling file ──
  auk_set_ebd_path(auk_ebd_path, overwrite = FALSE)
  f_ebd <- file.path(auk_ebd_path, "ebd_relMar-2026.txt")
  f_sed <- file.path(auk_ebd_path, "ebd_sampling_relMar-2026.txt")
  ebd_handle <- auk_ebd(f_ebd)
  sed_handle <- auk_sampling(f_sed)
  
  protocols <- auk::valid_protocols
  # Remove problematic protocols if needed (adjust indices as appropriate)
  # protocols <- protocols[-c(21, 23, 38)]
  
  checklists <- sed_handle %>%
    auk_bbox(bbox) %>%
    auk_protocol(protocols) %>%
    auk_complete() %>%
    auk_filter("eBird_filters/checklists.txt", overwrite = TRUE) %>%
    read_sampling()
  
  checklists <- checklists %>%
    filter(!(protocol_name == "Traveling" &
               (duration_minutes > 180 | effort_distance_km > 3)),
           !(protocol_name == "Historical" &
               (effort_distance_km > 3)))
  
  checklists <- st_as_sf(checklists,
                          coords = c("longitude", "latitude"),
                          crs = wgs84_crs)
}

# ── Create Output Directories ───────────────────────────────────────────────
for (d in c("Maps", "AlphaHull", "RefinedHabitats", "FinalRange",
            "NN", "PresenceAbsences", "Spp_records", "eBird_text", "Scratch")) {
  dir.create(d, showWarnings = FALSE, recursive = TRUE)
}

# ══════════════════════════════════════════════════════════════════════════════
# MAIN LOOP
# ══════════════════════════════════════════════════════════════════════════════
start_idx <- ifelse(run_mode == "single", 1, batch_start_index)

for (i in start_idx:length(targets)) {
  has_error <- tryCatch({
    
    start_time <- Sys.time()
    
    sci_name1 <- as.character(targets[i])
    message("\n", paste(rep("═", 60), collapse = ""))
    message("Processing: ", sci_name1)
    message(paste(rep("═", 60), collapse = ""))
    
    sci_name_abbrv <- paste0(
      substring(sci_name1, 1, 3), "_",
      unlist(strsplit(sci_name1, " "))[2]
    )
    report_table[i, "SciName"] <- sci_name1
    
    # ── BirdLife range & elevation ──
    spp_bl <- all_spp %>% filter(sci_name == sci_name1)
    
    # st_write(spp_bl,
    #          paste0("AlphaHull/", sci_name_abbrv, "_bl.gpkg"),
    #          delete_dsn = TRUE, quiet = TRUE)
    
    spp_elev <- bl_elev %>%
      filter(sci.name == sci_name1) %>%
      select(Min, Max)
    
    # Scratch directory for temp rasters
    scratch_dir <- file.path("Scratch", sci_name_abbrv)
    dir.create(scratch_dir, showWarnings = FALSE, recursive = TRUE)
    terraOptions(tempdir = scratch_dir)
    
    # ══════════════════════════════════════════════════════════════════════
    # LOAD eBird DATA
    # ══════════════════════════════════════════════════════════════════════
    
    if (run_mode == "single" && !is.null(single_ebd_file) && file.exists(single_ebd_file)) {
      # ── Direct read of single-species EBD file ──
      message("Reading single-species eBird file: ", single_ebd_file)
      ebd_sp <- read.delim(single_ebd_file, quote = "", stringsAsFactors = FALSE)
      
      # Standardise column names from raw eBird download format
      col_map_ebd <- c(
        "LATITUDE"                  = "decimalLatitude",
        "LONGITUDE"                 = "decimalLongitude",
        "LOCALITY"                  = "locality",
        "PROTOCOL.TYPE"             = "protocol_type",
        "PROTOCOL.NAME"             = "protocol_type",
        "DURATION.MINUTES"          = "duration_minutes",
        "EFFORT.DISTANCE.KM"       = "effort_distance_km",
        "SAMPLING.EVENT.IDENTIFIER" = "checklist_id",
        "OBSERVATION.DATE"          = "observation_date",
        "APPROVED"                  = "approved"
      )
      for (old_nm in names(col_map_ebd)) {
        if (old_nm %in% names(ebd_sp)) {
          names(ebd_sp)[names(ebd_sp) == old_nm] <- col_map_ebd[old_nm]
        }
      }
      
      # Filter approved records
      ebd_sp <- ebd_sp %>%
        filter(approved == 1 | approved == "1" | approved == TRUE)
      
    } else if (file.exists(paste0("eBird_text/", sci_name1, "_ebird.txt"))) {
      # ── Pre-filtered text file from previous run ──
      ebd_sp <- read.delim(paste0("eBird_text/", sci_name1, "_ebird.txt"),
                            stringsAsFactors = FALSE)
      ebd_sp <- ebd_sp %>%
        filter(APPROVED == 1) %>%
        rename(
          decimalLatitude    = LATITUDE,
          decimalLongitude   = LONGITUDE,
          locality           = LOCALITY,
          protocol_type      = PROTOCOL.TYPE,
          duration_minutes   = DURATION.MINUTES,
          effort_distance_km = EFFORT.DISTANCE.KM,
          checklist_id       = SAMPLING.EVENT.IDENTIFIER,
          observation_date   = OBSERVATION.DATE
        )
      
    } else {
      # ── Filter from full EBD via auk (batch mode) ──
      ebd_sp <- ebd_handle %>%
        auk_species(sci_name1) %>%
        auk_complete() %>%
        auk_filter(paste0("eBird_text/", sci_name1, "_ebird.txt"),
                   overwrite = TRUE) %>%
        read_ebd()
      ebd_sp <- ebd_sp %>%
        filter(approved == TRUE) %>%
        rename(
          decimalLatitude  = latitude,
          decimalLongitude = longitude
        )
    }
    
    # ── Clean & enrich ──
    # Handle duration/distance NAs for filtering
    if (!"duration_minutes" %in% names(ebd_sp))   ebd_sp$duration_minutes   <- NA_real_
    if (!"effort_distance_km" %in% names(ebd_sp)) ebd_sp$effort_distance_km <- NA_real_
    
    ebd_sp <- ebd_sp %>%
      filter(!(protocol_type == "Traveling" &
                 (duration_minutes > 180 | effort_distance_km > 3)))
    
    ebd_sp$observation_date <- as.Date(ebd_sp$observation_date)
    ebd_sp <- ebd_sp %>%
      mutate(
        year = year(observation_date),
        url  = paste0("https://ebird.org/checklist/", checklist_id),
        keep = ifelse(protocol_type %in% c("Historical", "Incidental"), "N", "Y")
      )
    
    # ── Historical / Incidental points ──
    if (keep.hi) {
      ebd_hi <- ebd_sp %>% filter(keep == "N")
      if (nrow(ebd_hi) > 0) {
        ebd_hi <- st_as_sf(ebd_hi,
                            coords = c("decimalLongitude", "decimalLatitude"),
                            crs = wgs84_crs)
      }
    }
    
    # st_write(ebd_hi,
    #          paste0("Spp_records/", sci_name_abbrv, "hi_ebd.gpkg"),
    #          delete_dsn = TRUE, quiet = TRUE)
    # 
    
    
    
    # ── Species presences ──
    species_df <- ebd_sp %>% filter(keep == "Y")
    
    if (validate) {
      species_test <- species_df %>%
        filter(observation_date >= quantile(observation_date, 0.8, type = 1))
      species_test <- species_test[!duplicated(species_test[, c("decimalLongitude", "decimalLatitude")]), ]
      species_test <- st_as_sf(species_test,
                                coords = c("decimalLongitude", "decimalLatitude"),
                                crs = wgs84_crs)
      
      species_train <- species_df %>%
        filter(observation_date < quantile(observation_date, 0.8, type = 1))
      species_train <- species_train[!duplicated(species_train[, c("decimalLongitude", "decimalLatitude")]), ]
      species_train <- st_as_sf(species_train,
                                 coords = c("decimalLongitude", "decimalLatitude"),
                                 crs = wgs84_crs)
      valid_table[i, "Train.Total"] <- nrow(species_train)
    }
    
    species_df <- species_df[!duplicated(species_df[, c("decimalLongitude", "decimalLatitude")]), ]
    species_sf <- st_as_sf(species_df,
                            coords = c("decimalLongitude", "decimalLatitude"),
                            crs = wgs84_crs)
    
    # Clip to land
    species_sf <- species_sf[st_intersects(species_sf, st_union(land), sparse = FALSE)[, 1], ]
    
    report_table[i, "TotalPresences"] <- nrow(species_sf)
    message("  Total presences: ", nrow(species_sf))
    
    # st_write(species_sf,
    #          paste0("Spp_records/", sci_name_abbrv, "_ebd.gpkg"),
    #          delete_dsn = TRUE, quiet = TRUE)
    
    # ══════════════════════════════════════════════════════════════════════
    # GBIF POINTS
    # ══════════════════════════════════════════════════════════════════════
    gbif_sf <- NULL
    if (keep.gbif) {
      gbif_raw <- occ_search(
        scientificName   = sci_name1,
        hasCoordinate    = TRUE,
        limit            = 5000,
        fields           = c("gbifID", "scientificName", "decimalLatitude",
                             "decimalLongitude", "issues", "basisOfRecord",
                             "year", "month", "day", "verbatimEventDate",
                             "collectionCode", "georeferenceVerificationStatus",
                             "identifier")
      )
      gbif <- gbif_raw$data
      if (!is.null(gbif) && nrow(gbif) > 0) {
        gbif <- gbif %>%
          filter(!is.na(year), issues == "" | issues == "cdround")
        
        if ("georeferenceVerificationStatus" %in% names(gbif)) {
          gbif <- gbif %>%
            filter(is.na(georeferenceVerificationStatus) |
                     !georeferenceVerificationStatus %in%
                     c("unverified", "verification required", "requires verification"))
        }
        if ("identifier" %in% names(gbif)) {
          gbif <- gbif %>% filter(!str_detect(identifier, "^OBS"))
        }
        
        gbif <- gbif[!duplicated(gbif[, c("decimalLongitude", "decimalLatitude")]), ]
        gbif$date <- ymd(paste(gbif$year, gbif$month, gbif$day))
        
        if (nrow(gbif) > 0) {
          gbif_sf <- st_as_sf(gbif,
                               coords = c("decimalLongitude", "decimalLatitude"),
                               crs = wgs84_crs)
        }
      }
    }
    
    # ══════════════════════════════════════════════════════════════════════
    # ALPHA HULL GENERATION
    # ══════════════════════════════════════════════════════════════════════
    hull_result <- generate_alpha_hull(
      points_sf   = species_sf,
      polygon_sf  = if (nrow(spp_bl) > 0) spp_bl else NULL,
      buffer_dist = buffer
    )
    alpha_val  <- hull_result$alpha
    alpha_hull <- hull_result$hull
    
    # st_write(alpha_hull,
    #          paste0("AlphaHull/", sci_name_abbrv, "_hull_",
    #                 round(alpha_val / 1000), ".gpkg"),
    #          delete_dsn = TRUE, quiet = TRUE)
    
    # ══════════════════════════════════════════════════════════════════════
    # HABITAT REFINEMENT
    # ══════════════════════════════════════════════════════════════════════
    habitat <- refine_habitat(forest, DEM,
                               presences_sf = species_sf,
                               hull_sf      = alpha_hull,
                               bl_min       = spp_elev$Min,
                               bl_max       = spp_elev$Max)
    species_sf <- habitat$Presences
    report_table[i, "ForestThresh"] <- habitat$ForestLimit
    report_table[i, "LowerElev"]    <- habitat$DEMLimit.Min
    report_table[i, "UpperElev"]    <- habitat$DEMLimit.Max
    habitat_refine <- habitat$HabitatRast
    
    cell_area <- terra::cellSize(habitat_refine, unit = "km")
    cell_area <- terra::mask(cell_area, habitat_refine)
    report_table[i, "TotalAOH"] <- sum(values(cell_area), na.rm = TRUE)
    
    # terra::writeRaster(habitat_refine,
    #                    paste0("RefinedHabitats/", sci_name_abbrv, "_habitat.tif"),
    #                    overwrite = TRUE)
    
    # ══════════════════════════════════════════════════════════════════════
    # PRESENCE / ABSENCE
    # ══════════════════════════════════════════════════════════════════════
    effort <- presence_absence(
      checklists_sf = checklists,
      presences_sf  = species_sf,
      hull_sf       = alpha_hull,
      habitat       = habitat_refine,
      distance      = non.detect.size,
      threshold     = non.detect.thresh
    )
    nn_points     <- effort$Points
    non_detection <- effort$NonDetection
    
    # st_write(nn_points,
    #          paste0("PresenceAbsences/", sci_name_abbrv, "_points.gpkg"),
    #          delete_dsn = TRUE, quiet = TRUE)
    
    terra::writeRaster(non_detection,
                       paste0("PresenceAbsences/", sci_name_abbrv, "_non_detection.tif"),
                       overwrite = TRUE)
    
    # ══════════════════════════════════════════════════════════════════════
    # NEAREST-NEIGHBOUR INTERPOLATION
    # ══════════════════════════════════════════════════════════════════════
    nn <- nn_interpolate(nn_points, habitat_refine)
    
    # terra::writeRaster(nn,
    #                    paste0("NN/", sci_name_abbrv, "_NN.tif"),
    #                    overwrite = TRUE)
    
    final_range <- terra::mask(habitat_refine, nn)
    cell_area <- terra::cellSize(final_range, unit = "km")
    cell_area <- terra::mask(cell_area, final_range)
    report_table[i, "AOH"]  <- sum(values(cell_area), na.rm = TRUE)
    report_table[i, "PAOH"] <- report_table[i, "TotalAOH"] - report_table[i, "AOH"]
    
    # terra::writeRaster(final_range,
    #                    paste0("FinalRange/", sci_name_abbrv, ".tif"),
    #                    overwrite = TRUE)
    
    # ── IUCN comparison ──
    if (nrow(spp_bl) > 0) {
      spp_bl_vect <- vect(spp_bl)
      report_table[i, "IUCNArea"] <- sum(terra::expanse(spp_bl_vect, unit = "km"))
      
      IUCN_TAOH <- terra::mask(habitat_refine, spp_bl_vect)
      ca <- terra::mask(terra::cellSize(IUCN_TAOH, unit = "km"), IUCN_TAOH)
      report_table[i, "IUCN.TAOH"]     <- sum(values(ca), na.rm = TRUE)
      report_table[i, "IUCN.TAOH.Per"] <- report_table[i, "IUCN.TAOH"] /
        report_table[i, "TotalAOH"] * 100
      
      IUCN_AOH <- terra::mask(final_range, spp_bl_vect)
      ca <- terra::mask(terra::cellSize(IUCN_AOH, unit = "km"), IUCN_AOH)
      report_table[i, "IUCN.AOH"]     <- sum(values(ca), na.rm = TRUE)
      report_table[i, "IUCN.AOH.Per"] <- report_table[i, "IUCN.AOH"] /
        report_table[i, "AOH"] * 100
      report_table[i, "IUCN.PAOH"]     <- report_table[i, "IUCN.TAOH"] -
        report_table[i, "IUCN.AOH"]
      report_table[i, "IUCN.PAOH.Per"] <- report_table[i, "IUCN.PAOH"] /
        report_table[i, "PAOH"] * 100
    }
    
    # ══════════════════════════════════════════════════════════════════════
    # VALIDATION (optional)
    # ══════════════════════════════════════════════════════════════════════
    if (validate) {
      message("Running Validation...")
      valid_table[i, "SciName"] <- sci_name1
      
      train_hull <- generate_alpha_hull(
        points_sf   = species_train,
        polygon_sf  = if (nrow(spp_bl) > 0) spp_bl else NULL,
        buffer_dist = buffer
      )
      train_hull_sf <- train_hull$hull
      
      train_habitat <- refine_habitat(forest, DEM,
                                       presences_sf = species_train,
                                       hull_sf      = train_hull_sf,
                                       bl_min       = spp_elev$Min,
                                       bl_max       = spp_elev$Max)
      valid_table[i, "ForestThresh"] <- train_habitat$ForestLimit
      valid_table[i, "LowerElev"]    <- train_habitat$DEMLimit.Min
      valid_table[i, "UpperElev"]    <- train_habitat$DEMLimit.Max
      train_hab_refine <- train_habitat$HabitatRast
      
      ca <- terra::mask(terra::cellSize(train_hab_refine, unit = "km"), train_hab_refine)
      valid_table[i, "TotalAOH"]        <- sum(values(ca), na.rm = TRUE)
      valid_table[i, "TotalAOH.Change"] <- valid_table[i, "TotalAOH"] -
        report_table[i, "TotalAOH"]
      
      train_effort <- presence_absence(
        checklists_sf = checklists,
        presences_sf  = species_train,
        hull_sf       = train_hull_sf,
        habitat       = train_hab_refine,
        distance      = non.detect.size,
        threshold     = non.detect.thresh
      )
      train_nn <- nn_interpolate(train_effort$Points, train_hab_refine)
      train_final <- terra::mask(train_hab_refine, train_nn)
      
      ca <- terra::mask(terra::cellSize(train_final, unit = "km"), train_final)
      valid_table[i, "AOH"]        <- sum(values(ca), na.rm = TRUE)
      valid_table[i, "AOH.Change"] <- valid_table[i, "AOH"] - report_table[i, "AOH"]
      valid_table[i, "PAOH"]        <- valid_table[i, "TotalAOH"] - valid_table[i, "AOH"]
      valid_table[i, "PAOH.Change"] <- valid_table[i, "PAOH"] - report_table[i, "PAOH"]
      
      # Test points in hull
      test_in_hull <- st_intersects(species_test, alpha_hull, sparse = FALSE)[, 1]
      valid_table[i, "Valid.Total"]    <- nrow(species_test)
      valid_table[i, "Valid.Miss.Num"] <- sum(!test_in_hull)
      valid_table[i, "Valid.Miss.Per"] <- valid_table[i, "Valid.Miss.Num"] /
        nrow(species_test) * 100
    }
    
    # ══════════════════════════════════════════════════════════════════════
    # MAPPING
    # ══════════════════════════════════════════════════════════════════════
    message("Mapping Results...")
    
    # Convert terra rasters to raster::raster for leaflet compatibility
    hab_refine_r <- raster::raster(habitat_refine)
    final_range_r <- raster::raster(final_range)
    
    # Convert alpha hull to sp for leaflet::addPolygons
    alpha_hull_sp <- as(alpha_hull, "Spatial")
    
    suppressWarnings(
      range_map <- leaflet() %>%
        addProviderTiles(providers$Esri.WorldTopoMap) %>%
        addRasterImage(hab_refine_r, colors = hab_refine_col,
                       opacity = 0.7, group = "Full Map") %>%
        addRasterImage(final_range_r, colors = hab_final_col,
                       opacity = 1, group = "Full Map") %>%
        addPolygons(data = alpha_hull_sp, stroke = TRUE,
                    color = alpha_col, opacity = 1, weight = 3,
                    fillOpacity = 0) %>%
        addLayersControl(
          overlayGroups = c("BirdLife Range", "eBird Presences", "Non-Detection"),
          options = layersControlOptions(collapsed = FALSE)
        ) %>%
        addMiniMap(tiles = providers$Esri.WorldTopoMap,
                   width = 150, height = 150) %>%
        addLegend("topright",
                  colors = legend_cols, labels = legend_values,
                  opacity = 1,
                  title = paste(sci_name1, "<br> Alpha =",
                                floor(alpha_val / 1000))) %>%
        addScaleBar(options = scaleBarOptions(metric = TRUE, imperial = FALSE))
    )
    
    # BirdLife range overlay
    if (nrow(spp_bl) > 0) {
      spp_bl_sp <- as(spp_bl, "Spatial")
      range_map <- range_map %>%
        addPolygons(data = spp_bl_sp, color = iucn_col, opacity = 1,
                    weight = 4, fillOpacity = 0, group = "BirdLife Range")
    }
    
    # Non-detection overlay
    if (any(!is.na(values(non_detection)))) {
      nd_poly <- terra::as.polygons(non_detection) %>% st_as_sf()
      nd_vals <- nd_poly[[1]]
      nd_color <- colorNumeric(palette = "YlOrRd", domain = nd_vals)
      nd_sp <- as(nd_poly, "Spatial")
      
      range_map <- range_map %>%
        addPolygons(
          data = nd_sp,
          fillColor   = ~nd_color(nd_vals),
          color       = ~nd_color(nd_vals),
          opacity = 1, weight = 1, fillOpacity = 0.75,
          popup = ~paste("<b>Absences: </b>", nd_vals, "<br>"),
          group = "Non-Detection"
        ) %>%
        addLegend("bottomleft", pal = nd_color, values = nd_vals,
                  title = "Number of Absences", opacity = 1)
    }
    
    # GBIF overlay
    if (keep.gbif && !is.null(gbif_sf) && nrow(gbif_sf) > 0) {
      gbif_sp <- as(gbif_sf, "Spatial")
      range_map <- range_map %>%
        addCircleMarkers(
          data = gbif_sp, radius = 4,
          fillColor = "#FF00FF", fillOpacity = 1,
          stroke = TRUE, opacity = 1, weight = 1, color = "#4d004d",
          popup = ~paste("<b>Type: </b>", basisOfRecord, "<br>",
                         "<b>Date: </b>", date, "<br>",
                         "<b>GBIF ID: </b>", gbifID),
          group = "GBIF Records"
        )
    }
    
    # Historical/Incidental overlay
    if (keep.hi && exists("ebd_hi") && nrow(ebd_hi) > 0) {
      ebd_hi_sp <- as(ebd_hi, "Spatial")
      range_map <- range_map %>%
        addCircleMarkers(
          data = ebd_hi_sp, radius = 4,
          fillColor = "#414141", fillOpacity = 1,
          stroke = TRUE, opacity = 0.5, weight = 1, color = "#000000",
          popup = ~paste("<b>Protocol: </b>", protocol_type, "<br>",
                         "<b>Date: </b>", observation_date, "<br>",
                         "<b>Checklist: </b>",
                         "<a href='", url, "' target='_blank'>",
                         checklist_id, "</a>"),
          group = "Historical/Incidental"
        )
    }
    
    # Species presence overlay
    species_sp <- as(species_sf, "Spatial")
    range_map <- range_map %>%
      addCircleMarkers(
        data = species_sp, radius = 4,
        fillColor = "#a9eb75", fillOpacity = 1,
        stroke = TRUE, opacity = 1, weight = 1, color = "#4d7e29",
        popup = ~paste("<b>Protocol: </b>", protocol_type, "<br>",
                        "<b>Date: </b>", observation_date, "<br>",
                        "<b>Elevation: </b>", elevation, "<br>",
                        "<b>Forest Cover: </b>", forest_cover, "<br>",
                        "<b>Locality: </b>", locality, "<br>",
                        "<b>Checklist: </b>",
                        "<a href='", url, "' target='_blank'>",
                        checklist_id, "</a>"),
        group = "eBird Presences"
      )
    
    # Save map
    htmlwidgets::saveWidget(
      range_map,
      file = normalizePath(
        paste0("Maps/", sci_name_abbrv, "_",
               floor(alpha_val / 1000), ".html"),
        mustWork = FALSE
      ),
      selfcontained = TRUE
    )
    
    end_time <- Sys.time()
    report_table[i, "Time"] <- as.numeric(difftime(end_time, start_time, units = "mins"))
    
    # Cleanup scratch
    unlink(scratch_dir, recursive = TRUE)
    
    message("  Completed in ", round(report_table[i, "Time"], 1), " minutes")
    
  }, error = function(e) conditionMessage(e))
  
  if (is.null(has_error) || has_error == 0) {
    next
  } else {
    report_table[i, "Errors"] <- has_error
    message("  ERROR: ", has_error)
    has_error <- NULL
  }
}




# ── Save Results ─────────────────────────────────────────────────────────────
write.csv(report_table, "Report_Table.csv", row.names = FALSE)
if (validate) write.csv(valid_table, "Validation_Table.csv", row.names = FALSE)

message("\n", paste(rep("═", 60), collapse = ""))
message("Pipeline complete. Results saved.")
message(paste(rep("═", 60), collapse = ""))
