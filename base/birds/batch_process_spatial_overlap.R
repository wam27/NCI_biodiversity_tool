# SIMPLIFIED BATCH PROCESSING SCRIPT
# Direct replacement for your original code with multi-source support

library(terra)
library(sf)
library(dplyr)

# ============================================================================
# QUICK SETUP - EDIT THESE PATHS
# ============================================================================

# Set your working directory
# setwd("your/working/directory")

# Load your species table (must have columns: sci_name, short_name, sciname2, sis_id)
species_table <- read.csv("Data/AOHs/Birds_AOH.csv", fileEncoding = "latin1")

# Load NCI_CA data
NCI_CA <- vect(paste0("Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp")) #Area de Conservación
NCI_CA$CA_ID <- seq_len(nrow(NCI_CA))
NCI_CA_merged <- aggregate(NCI_CA)

# Define which species to analyze (or set to NULL for all species)
species_to_analyze <- c(
  "Aegolius ridgwayi",
  "Abellia abeillei",
  "Asio otus"
)
# Or analyze all: species_to_analyze <- NULL

# ============================================================================
# FOLDER CONFIGURATION
# ============================================================================

folders <- list(
  folder1 = list(
    path = "Data/AOHs/Huang_2021/myapp/data/Polygons/Species AOH",
    column = "short_name",
    pattern = function(x) paste0(x, "_poly.shp"),
    type = "vector"
  ),
  folder2 = list(
    path = "D:/Projects2026/NCI_2026/Data/AOHs/Birds_713_Carrillo-Restrepo_2025/6_AOH_Maps/6_AOH_Maps",
    column = "sciname2",
    pattern = function(x) paste0(x, "_AOH.tif"),
    type = "raster"
  ),
  folder3 = list(
    path_mig = "Data/AOHs/Lumbierres_2022/Birds/migratory",
    path_nonmig = "Data/AOHs/Lumbierres_2022/Birds/non_migratory",
    column = "sciname2",
    type = "raster_complex"
  ),
  folder4 = list(
    path = "Data/Ranges/BIRDS_HBW_Birdlife/area-habitat",
    column = "sis_id",
    type = "raster_iucn"
  )
)

# ============================================================================
# CORE FUNCTIONS
# ============================================================================

find_and_load_species <- function(species_row, folders) {
  
  # Try Folder 1: Huang 2021 shapefiles
  if (!is.na(species_row[[folders$folder1$column]])) {
    filename <- folders$folder1$pattern(species_row[[folders$folder1$column]])
    filepath <- file.path(folders$folder1$path, filename)
    if (file.exists(filepath)) {
      return(list(data = vect(filepath), source = "Huang_2021"))
    }
  }
  
  # Try Folder 2: Carrillo-Restrepo rasters
  if (!is.na(species_row[[folders$folder2$column]])) {
    filename <- folders$folder2$pattern(species_row[[folders$folder2$column]])
    filepath <- file.path(folders$folder2$path, filename)
    if (file.exists(filepath)) {
      return(list(data = rast(filepath), source = "Carrillo-Restrepo_2025"))
    }
  }
  
  # Try Folder 3: Lumbierres 2022
  if (!is.na(species_row[[folders$folder3$column]])) {
    sciname2 <- species_row[[folders$folder3$column]]
    
    # Check non_migratory first (simpler)
    nonmig_dirs <- list.dirs(folders$folder3$path_nonmig, recursive = TRUE, full.names = TRUE)
    for (dir in nonmig_dirs) {
      filepath <- file.path(dir, paste0(sciname2, ".tif"))
      if (file.exists(filepath)) {
        return(list(data = rast(filepath), source = "Lumbierres_2022_nonmig"))
      }
    }
    
    # Check migratory
    mig_dirs <- list.dirs(folders$folder3$path_mig, recursive = TRUE, full.names = TRUE)
    for (dir in mig_dirs) {
      file_b <- file.path(dir, paste0(sciname2, "_B.tif"))
      file_r <- file.path(dir, paste0(sciname2, "_R.tif"))
      
      if (file.exists(file_b) && file.exists(file_r)) {
        # Merge both
        rast_b <- rast(file_b)
        rast_r <- rast(file_r)
        merged <- max(rast_b, rast_r)
        return(list(data = merged, source = "Lumbierres_2022_mig_merged"))
      } else if (file.exists(file_b)) {
        return(list(data = rast(file_b), source = "Lumbierres_2022_mig_B"))
      } else if (file.exists(file_r)) {
        return(list(data = rast(file_r), source = "Lumbierres_2022_mig_R"))
      }
    }
  }
  
  # Try Folder 4: IUCN/HBW
  if (!is.na(species_row[[folders$folder4$column]])) {
    sis_id <- species_row[[folders$folder4$column]]
    file_res <- file.path(folders$folder4$path, paste0("FRC_", sis_id, "_Resident.tif"))
    file_bre <- file.path(folders$folder4$path, paste0("FRC_", sis_id, "_Breeding.tif"))
    
    if (file.exists(file_res) && file.exists(file_bre)) {
      # Merge both
      rast_res <- rast(file_res)
      rast_bre <- rast(file_bre)
      merged <- max(rast_res, rast_bre)
      return(list(data = merged, source = "IUCN_HBW_merged"))
    } else if (file.exists(file_res)) {
      return(list(data = rast(file_res), source = "IUCN_HBW_Resident"))
    } else if (file.exists(file_bre)) {
      return(list(data = rast(file_bre), source = "IUCN_HBW_Breeding"))
    }
  }
  
  return(NULL)
}

# Convert raster to vector for spatial operations
raster_to_vector <- function(rast_data, threshold = 0) {
  rast_binary <- rast_data > threshold
  poly <- as.polygons(rast_binary, values = TRUE)
  poly <- poly[poly[[1]] == 1, ]
  return(poly)
}

# ============================================================================
# MAIN PROCESSING (equivalent to your original code)
# ============================================================================

process_species <- function(species_table, nci_ca, species_list = NULL) {
  
  # Filter species if list provided
  if (!is.null(species_list)) {
    species_table <- species_table %>%
      filter(sciname %in% species_list)
  }
  
  # Initialize results
  all_species_data <- list()
  results_df <- data.frame(
    sciname = character(),
    found = logical(),
    source = character(),
    intersects = logical(),
    stringsAsFactors = FALSE
  )
  
  cat(sprintf("\nProcessing %d species...\n\n", nrow(species_table)))
  
  for (i in 1:nrow(species_table)) {
    species_row <- species_table[i, ]
    sciname <- species_row$sciname
    
    cat(sprintf("[%d/%d] %s ... ", i, nrow(species_table), sciname))
    
    # Find and load species data
    result <- find_and_load_species(species_row, folders)
    
    if (is.null(result)) {
      cat("NOT FOUND\n")
      results_df <- rbind(results_df, data.frame(
        sciname = sciname,
        found = FALSE,
        source = NA,
        intersects = NA,
        stringsAsFactors = FALSE
      ))
      next
    }
    
    cat(sprintf("Found (%s) ... ", result$source))
    
    # Convert raster to vector if needed
    species_data <- result$data
    if (inherits(species_data, "SpatRaster")) {
      species_data <- raster_to_vector(species_data)
    }
    
    # Check intersection with NCI_CA
    # This is equivalent to: relate(species_data, NCI_CA, relation="intersects")
    overlap <- relate(species_data, nci_ca, relation = "intersects")
    
    if (any(overlap)) {
      # Extract overlapping portions
      # Equivalent to: species_data[overlap]
      species_in_nci <- species_data[overlap]
      all_species_data[[sciname]] <- species_in_nci
      cat("INTERSECTS ✓\n")
      
      results_df <- rbind(results_df, data.frame(
        sciname = sciname,
        found = TRUE,
        source = result$source,
        intersects = TRUE,
        stringsAsFactors = FALSE
      ))
    } else {
      cat("No intersection ✗\n")
      results_df <- rbind(results_df, data.frame(
        sciname = sciname,
        found = TRUE,
        source = result$source,
        intersects = FALSE,
        stringsAsFactors = FALSE
      ))
    }
  }
  
  return(list(
    species_data = all_species_data,
    results = results_df
  ))
}

# ============================================================================
# RUN THE ANALYSIS
# ============================================================================

# This replaces your original 3 lines of code:
# Birds_in_NCI_CA <- relate(HBW_ALL_ENR, NCI_CA_merged, relation="intersects")
# Birds_in_NCI_CA2 <- HBW_ALL_ENR[Birds_in_NCI_CA]
# Bird_spp <- aggregate(Birds_in_NCI_CA2, by="sci_name", fun="first")

# Run the analysis
output <- process_species(species_table, NCI_CA_merged, species_to_analyze)

# Extract results
Birds_in_NCI_CA2_list <- output$species_data  # List of species data that intersect
results_summary <- output$results              # Summary table

# ============================================================================
# AGGREGATE RESULTS (equivalent to your aggregate step)
# ============================================================================

# If you want to combine all species into one spatial object:
if (length(Birds_in_NCI_CA2_list) > 0) {
  # Combine all species vectors
  Birds_in_NCI_CA2_combined <- do.call(rbind, Birds_in_NCI_CA2_list)
  
  # Aggregate by species name (if you added sci_name as an attribute)
  # Bird_spp <- aggregate(Birds_in_NCI_CA2_combined, by="sci_name", fun="first")
}

# ============================================================================
# VIEW RESULTS
# ============================================================================

cat("\n" , rep("=", 60), "\n", sep="")
cat("SUMMARY STATISTICS\n")
cat(rep("=", 60), "\n", sep="")
cat(sprintf("Total species analyzed: %d\n", nrow(results_summary)))
cat(sprintf("Species found: %d (%.1f%%)\n", 
            sum(results_summary$found), 
            100 * sum(results_summary$found) / nrow(results_summary)))
cat(sprintf("Species NOT found: %d\n", sum(!results_summary$found)))
cat(sprintf("Species intersecting NCI_CA: %d\n", sum(results_summary$intersects, na.rm = TRUE)))

cat("\nBreakdown by source:\n")
print(table(results_summary$source, useNA = "ifany"))

# Save results
write.csv(results_summary, "spatial_overlap_results.csv", row.names = FALSE)
cat("\nResults saved to: spatial_overlap_results.csv\n")

# Species not found
species_not_found <- results_summary %>%
  filter(!found) %>%
  pull(sci_name)

if (length(species_not_found) > 0) {
  cat("\nSpecies NOT found in any folder:\n")
  for (sp in species_not_found) {
    cat("  -", sp, "\n")
  }
}

cat("\nDone!\n")
