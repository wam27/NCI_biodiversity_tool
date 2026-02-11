# Spatial Overlapping with Multi-Source Species Data Search
# This script searches for species data across 4 different folders in a hierarchical manner
# and performs spatial overlap analysis with NCI_CA data

library(terra)
library(sf)
library(dplyr)

# ============================================================================
# CONFIGURATION
# ============================================================================

# Define folder paths
FOLDER1_PATH <- "Data/AOHs/Huang_2021/myapp/data/Polygons/Species AOH"
FOLDER2_PATH <- "D:/Projects2026/NCI_2026/Data/AOHs/Birds_713_Carrillo-Restrepo_2025/6_AOH_Maps/6_AOH_Maps"
FOLDER3_MIGRATORY <- "Data/AOHs/Lumbierres_2022/Birds/migratory"
FOLDER3_NONMIGRATORY <- "Data/AOHs/Lumbierres_2022/Birds/non_migratory"
FOLDER4_PATH <- "Data/Ranges/BIRDS_HBW_Birdlife/area-habitat"

# Load your species datatable (adjust path as needed)
# species_table should have columns: sci_name, short_name, sciname2, sis_id, Genus, species
# Example: species_table <- read.csv("your_species_table.csv")

# Load NCI_CA data (adjust path as needed)
# NCI_CA_merged <- vect("path/to/NCI_CA_merged.shp")

# ============================================================================
# HELPER FUNCTIONS
# ============================================================================

#' Find species file in Folder 1 (Huang 2021 - Shapefiles)
#' Pattern: Aeg_ridgwayi_poly.shp
find_folder1 <- function(short_name, folder_path) {
  if (is.na(short_name) || short_name == "") return(NULL)
  
  file_pattern <- paste0(short_name, "_poly.shp")
  file_path <- file.path(folder_path, file_pattern)
  
  if (file.exists(file_path)) {
    return(list(path = file_path, type = "vector", source = "Huang_2021"))
  }
  return(NULL)
}

#' Find species file in Folder 2 (Carrillo-Restrepo 2025 - Rasters)
#' Pattern: Aegolius_ridgwayi_AOH.tif
find_folder2 <- function(sciname2, folder_path) {
  if (is.na(sciname2) || sciname2 == "") return(NULL)
  
  file_pattern <- paste0(sciname2, "_AOH.tif")
  file_path <- file.path(folder_path, file_pattern)
  
  if (file.exists(file_path)) {
    return(list(path = file_path, type = "raster", source = "Carrillo-Restrepo_2025"))
  }
  return(NULL)
}

#' Find species file in Folder 3 (Lumbierres 2022 - Rasters)
#' Searches in both migratory and non_migratory folders
#' For migratory: looks for _B or _R files and merges if both exist
#' For non_migratory: looks for simple pattern
find_folder3 <- function(sciname2, folder_migratory, folder_nonmigratory) {
  if (is.na(sciname2) || sciname2 == "") return(NULL)
  
  # First try non_migratory (simpler)
  # Need to search through order subfolders
  nonmig_dirs <- list.dirs(folder_nonmigratory, recursive = TRUE, full.names = TRUE)
  
  for (dir in nonmig_dirs) {
    file_pattern <- paste0(sciname2, ".tif")
    file_path <- file.path(dir, file_pattern)
    
    if (file.exists(file_path)) {
      return(list(path = file_path, type = "raster", source = "Lumbierres_2022_nonmig"))
    }
  }
  
  # Try migratory
  mig_dirs <- list.dirs(folder_migratory, recursive = TRUE, full.names = TRUE)
  
  for (dir in mig_dirs) {
    file_b <- file.path(dir, paste0(sciname2, "_B.tif"))
    file_r <- file.path(dir, paste0(sciname2, "_R.tif"))
    
    has_b <- file.exists(file_b)
    has_r <- file.exists(file_r)
    
    if (has_b && has_r) {
      # Both exist - need to merge
      return(list(path = c(file_b, file_r), type = "raster_merge", source = "Lumbierres_2022_mig"))
    } else if (has_b) {
      return(list(path = file_b, type = "raster", source = "Lumbierres_2022_mig"))
    } else if (has_r) {
      return(list(path = file_r, type = "raster", source = "Lumbierres_2022_mig"))
    }
  }
  
  return(NULL)
}

#' Find species file in Folder 4 (IUCN/HBW - Rasters)
#' Pattern: FRC_22679464_Resident.tif or FRC_22679464_Breeding.tif
#' Merges if both exist, ignores _Nonbreeding
find_folder4 <- function(sis_id, folder_path) {
  if (is.na(sis_id) || sis_id == "") return(NULL)
  
  file_resident <- file.path(folder_path, paste0("FRC_", sis_id, "_Resident.tif"))
  file_breeding <- file.path(folder_path, paste0("FRC_", sis_id, "_Breeding.tif"))
  
  has_resident <- file.exists(file_resident)
  has_breeding <- file.exists(file_breeding)
  
  if (has_resident && has_breeding) {
    # Both exist - need to merge
    return(list(path = c(file_resident, file_breeding), type = "raster_merge", source = "IUCN_HBW"))
  } else if (has_resident) {
    return(list(path = file_resident, type = "raster", source = "IUCN_HBW"))
  } else if (has_breeding) {
    return(list(path = file_breeding, type = "raster", source = "IUCN_HBW"))
  }
  
  return(NULL)
}

#' Search for species data across all folders in order
#' Returns the first match found
search_species_data <- function(species_row, folder1, folder2, folder3_mig, folder3_nonmig, folder4) {
  
  sci_name <- species_row$sci_name
  
  # Try Folder 1 first
  result <- find_folder1(species_row$short_name, folder1)
  if (!is.null(result)) {
    result$sci_name <- sci_name
    return(result)
  }
  
  # Try Folder 2
  result <- find_folder2(species_row$sciname2, folder2)
  if (!is.null(result)) {
    result$sci_name <- sci_name
    return(result)
  }
  
  # Try Folder 3
  result <- find_folder3(species_row$sciname2, folder3_mig, folder3_nonmig)
  if (!is.null(result)) {
    result$sci_name <- sci_name
    return(result)
  }
  
  # Try Folder 4
  result <- find_folder4(species_row$sis_id, folder4)
  if (!is.null(result)) {
    result$sci_name <- sci_name
    return(result)
  }
  
  # Not found in any folder
  return(list(sci_name = sci_name, found = FALSE))
}

#' Load and prepare species data (raster or vector)
#' Handles merging when multiple files need to be combined
load_species_data <- function(file_info) {
  
  if (is.null(file_info) || (!is.null(file_info$found) && file_info$found == FALSE)) {
    return(NULL)
  }
  
  if (file_info$type == "vector") {
    # Load shapefile
    data <- vect(file_info$path)
    return(data)
    
  } else if (file_info$type == "raster") {
    # Load single raster
    data <- rast(file_info$path)
    return(data)
    
  } else if (file_info$type == "raster_merge") {
    # Load and merge multiple rasters
    rasters <- lapply(file_info$path, rast)
    
    # Merge rasters (using max or mosaic depending on your needs)
    # Option 1: Use max value where they overlap
    merged <- do.call(max, rasters)
    
    # Option 2: Use mosaic for more complex merging
    # merged <- do.call(mosaic, c(rasters, fun = "max"))
    
    return(merged)
  }
  
  return(NULL)
}

#' Convert raster to vector for spatial analysis if needed
#' This allows using the relate() function similar to your original code
raster_to_vector <- function(rast_data, threshold = 0) {
  # Convert raster to polygons
  # Only keep cells with values > threshold
  rast_binary <- rast_data > threshold
  poly <- as.polygons(rast_binary, values = TRUE)
  # Keep only polygons where value is TRUE (presence)
  poly <- poly[poly[[1]] == 1, ]
  return(poly)
}

# ============================================================================
# MAIN ANALYSIS FUNCTION
# ============================================================================

#' Perform spatial overlap analysis for multiple species
#' 
#' @param species_table Data frame with species information
#' @param nci_ca_data SpatVector of NCI CA boundaries
#' @param species_list Optional vector of species names to analyze (if NULL, analyzes all)
#' @return Data frame with results
analyze_spatial_overlap <- function(species_table, nci_ca_data, species_list = NULL) {
  
  # Filter to specific species if provided
  if (!is.null(species_list)) {
    species_table <- species_table %>%
      filter(sci_name %in% species_list)
  }
  
  results <- data.frame(
    sci_name = character(),
    found = logical(),
    source = character(),
    intersects_nci = logical(),
    error = character(),
    stringsAsFactors = FALSE
  )
  
  cat("Starting analysis for", nrow(species_table), "species...\n\n")
  
  for (i in 1:nrow(species_table)) {
    species_row <- species_table[i, ]
    sci_name <- species_row$sci_name
    
    cat(sprintf("[%d/%d] Processing: %s\n", i, nrow(species_table), sci_name))
    
    # Search for species data
    file_info <- search_species_data(
      species_row,
      FOLDER1_PATH,
      FOLDER2_PATH,
      FOLDER3_MIGRATORY,
      FOLDER3_NONMIGRATORY,
      FOLDER4_PATH
    )
    
    # Check if found
    if (is.null(file_info) || (!is.null(file_info$found) && file_info$found == FALSE)) {
      cat(sprintf("  ⚠ Species not found in any folder: %s\n\n", sci_name))
      results <- rbind(results, data.frame(
        sci_name = sci_name,
        found = FALSE,
        source = NA,
        intersects_nci = NA,
        error = "Not found in any folder",
        stringsAsFactors = FALSE
      ))
      next
    }
    
    cat(sprintf("  ✓ Found in: %s\n", file_info$source))
    
    # Try to load and analyze
    tryCatch({
      # Load species data
      species_data <- load_species_data(file_info)
      
      if (is.null(species_data)) {
        stop("Failed to load species data")
      }
      
      # Convert raster to vector if needed
      if (inherits(species_data, "SpatRaster")) {
        cat("  → Converting raster to vector...\n")
        species_data <- raster_to_vector(species_data)
      }
      
      # Perform spatial overlap analysis
      cat("  → Checking intersection with NCI_CA...\n")
      overlap <- relate(species_data, nci_ca_data, relation = "intersects")
      intersects <- any(overlap)
      
      cat(sprintf("  %s Intersects NCI_CA: %s\n\n", 
                  ifelse(intersects, "✓", "✗"), 
                  intersects))
      
      results <- rbind(results, data.frame(
        sci_name = sci_name,
        found = TRUE,
        source = file_info$source,
        intersects_nci = intersects,
        error = NA,
        stringsAsFactors = FALSE
      ))
      
    }, error = function(e) {
      cat(sprintf("  ✗ Error processing species: %s\n\n", e$message))
      results <<- rbind(results, data.frame(
        sci_name = sci_name,
        found = TRUE,
        source = file_info$source,
        intersects_nci = NA,
        error = as.character(e$message),
        stringsAsFactors = FALSE
      ))
    })
  }
  
  return(results)
}

# ============================================================================
# EXAMPLE USAGE
# ============================================================================

# Example of how to use the functions:
#
# # Load your data
# species_table <- read.csv("species_data.csv")
# NCI_CA_merged <- vect("NCI_CA_boundaries.shp")
#
# # Option 1: Analyze all species
# results <- analyze_spatial_overlap(species_table, NCI_CA_merged)
#
# # Option 2: Analyze specific species
# species_to_analyze <- c("Aegolius ridgwayi", "Abellia abeillei", "Asio otus")
# results <- analyze_spatial_overlap(species_table, NCI_CA_merged, species_to_analyze)
#
# # View results
# print(results)
#
# # Save results
# write.csv(results, "spatial_overlap_results.csv", row.names = FALSE)
#
# # Summary statistics
# cat("\n=== SUMMARY ===\n")
# cat(sprintf("Total species analyzed: %d\n", nrow(results)))
# cat(sprintf("Species found: %d\n", sum(results$found)))
# cat(sprintf("Species not found: %d\n", sum(!results$found)))
# cat(sprintf("Species intersecting NCI_CA: %d\n", sum(results$intersects_nci, na.rm = TRUE)))
# cat(sprintf("Species with errors: %d\n", sum(!is.na(results$error))))
#
# # Breakdown by source
# cat("\n=== BY SOURCE ===\n")
# print(table(results$source, useNA = "ifany"))

# ============================================================================
# ADVANCED: Extract overlapping species data
# ============================================================================

#' Extract species data that overlaps with NCI_CA
#' Similar to your original: Birds_in_NCI_CA2 <- HBW_ALL_ENR[Birds_in_NCI_CA]
extract_overlapping_species <- function(species_table, nci_ca_data, species_list = NULL) {
  
  # Filter to specific species if provided
  if (!is.null(species_list)) {
    species_table <- species_table %>%
      filter(sci_name %in% species_list)
  }
  
  overlapping_species <- list()
  
  for (i in 1:nrow(species_table)) {
    species_row <- species_table[i, ]
    sci_name <- species_row$sci_name
    
    # Search for species data
    file_info <- search_species_data(
      species_row,
      FOLDER1_PATH,
      FOLDER2_PATH,
      FOLDER3_MIGRATORY,
      FOLDER3_NONMIGRATORY,
      FOLDER4_PATH
    )
    
    if (is.null(file_info) || (!is.null(file_info$found) && file_info$found == FALSE)) {
      next
    }
    
    tryCatch({
      # Load species data
      species_data <- load_species_data(file_info)
      
      if (is.null(species_data)) {
        next
      }
      
      # Convert raster to vector if needed
      if (inherits(species_data, "SpatRaster")) {
        species_data <- raster_to_vector(species_data)
      }
      
      # Check intersection
      overlap <- relate(species_data, nci_ca_data, relation = "intersects")
      
      if (any(overlap)) {
        # Extract overlapping portions
        species_subset <- species_data[overlap]
        overlapping_species[[sci_name]] <- species_subset
      }
      
    }, error = function(e) {
      # Skip species with errors
    })
  }
  
  return(overlapping_species)
}

# ============================================================================
# NOTES
# ============================================================================

# 1. Make sure all file paths are correct for your system
# 2. Adjust the raster_to_vector threshold if needed
# 3. The merging function uses max() - adjust if different logic needed
# 4. For large datasets, consider adding progress bars (progress package)
# 5. Consider parallelization for processing many species (parallel package)
