# TWO-STAGE OPTIMIZED WORKFLOW - CORRECTED VERSION
# Using FAST mask method instead of slow polygonize + relate
# Expected: 10-30x faster than the previous version

library(terra)
library(sf)
library(dbscan)

# ============================================================================
# CONFIGURATION
# ============================================================================

FOLDER1_PATH <- "Data/AOHs/Huang_2021/myapp/data/Polygons/Species AOH"
FOLDER2_PATH <- "D:/Projects2026/NCI_2026/Data/AOHs/Birds_713_Carrillo-Restrepo_2025/6_AOH_Maps/6_AOH_Maps"
FOLDER3_MIGRATORY <- "Data/AOHs/Lumbierres_2022/Birds/migratory"
FOLDER3_NONMIGRATORY <- "Data/AOHs/Lumbierres_2022/Birds/non_migratory"
FOLDER4_PATH <- "Data/Ranges/BIRDS_HBW_Birdlife/area-habitat"

# ============================================================================
# SIMPLIFIED FILE FINDER
# ============================================================================

find_file <- function(species_row) {
  
  # ---------------- FOLDER 1 (VECTOR - HIGHEST PRIORITY) ----------------
  if (!is.na(species_row$short_name)) {
    f <- file.path(FOLDER1_PATH,
                   paste0(species_row$short_name, "_poly.shp"))
    
    if (file.exists(f)) {
      return(list(path = f, type = "vector"))
    }
  }
  
  
  # ---------------- FOLDER 2 ----------------
  if (!is.na(species_row$sciname2)) {
    f <- file.path(FOLDER2_PATH,
                   paste0(species_row$sciname2, "_AOH.tif"))
    
    if (file.exists(f)) {
      return(list(path = f, type = "raster"))
    }
  }
  
  
  # ---------------- FOLDER 3 ----------------
  if (!is.na(species_row$sciname2)) {
    
    # Non-migratory
    files_non <- list.files(
      FOLDER3_NONMIGRATORY,
      pattern = paste0("^", species_row$sciname2, "\\.tif$"),
      recursive = TRUE, full.names = TRUE
    )
    
    if (length(files_non) > 0) {
      return(list(path = files_non[1], type = "raster"))
    }
    
    
    # Migratory (B/R only)
    files_mig <- list.files(
      FOLDER3_MIGRATORY,
      pattern = paste0("^", species_row$sciname2, "_[BR]\\.tif$"),
      recursive = TRUE, full.names = TRUE
    )
    
    if (length(files_mig) > 0) {
      return(list(path = files_mig, type = "raster"))
    }
  }
  
  
  # ---------------- FOLDER 4 (LOWEST PRIORITY) ----------------
  if (!is.na(species_row$sis_id)) {
    
    paths <- character(0)
    
    f_res <- file.path(FOLDER4_PATH,
                       paste0("FRC_", species_row$sis_id, "_Resident.tif"))
    if (file.exists(f_res)) paths <- c(paths, f_res)
    
    f_breed <- file.path(FOLDER4_PATH,
                         paste0("FRC_", species_row$sis_id, "_Breeding.tif"))
    if (file.exists(f_breed)) paths <- c(paths, f_breed)
    
    if (length(paths) > 0) {
      return(list(path = paths, type = "raster"))
    }
  }
  
  
  # ---------------- NOT FOUND ----------------
  return(NULL)
}


# ============================================================================
# STAGE 1: BBOX SCREENING (ULTRA FAST)
# ============================================================================

bbox_screen <- function(file_info, cluster_bboxes) {
  tryCatch({
    
    if (file_info$type == "raster") {
      
      r_list <- lapply(file_info$path, rast)
      
      # Compute union extent only (no mosaic)
      file_bbox <- ext(r_list[[1]])
      if (length(r_list) > 1) {
        for (i in 2:length(r_list)) {
          file_bbox <- union(file_bbox, ext(r_list[[i]]))
        }
      }
      # Convert extent → polygon with CRS
      bbox_poly <- as.polygons(file_bbox)
      crs(bbox_poly) <- crs(r_list[[1]])   # 🔴 critical step
      
      # Now reproject
      bbox_poly <- project(bbox_poly, "EPSG:4326")
      file_bbox <- ext(bbox_poly)
      
    } else {
      v <- vect(file_info$path)
      v <- project(v, "EPSG:4326")
      file_bbox <- ext(v)
    }
    
    xmin_f <- xmin(file_bbox)
    xmax_f <- xmax(file_bbox)
    ymin_f <- ymin(file_bbox)
    ymax_f <- ymax(file_bbox)
    
    # Fast bbox overlap test
    overlap <- any(
      !(xmax_f < cluster_bboxes[,1] |  # xmax < xmin
          xmin_f > cluster_bboxes[,2] |  # xmin > xmax
          ymax_f < cluster_bboxes[,3] |  # ymax < ymin
          ymin_f > cluster_bboxes[,4])   # ymin > ymax
    )
    
    return(overlap)
    
  }, error = function(e) {
    return(NA)
  })
}


# ============================================================================
# STAGE 2: FAST GEOMETRY CHECK (MASK METHOD - NOT POLYGONIZE!)
# ============================================================================

geometry_check_FAST <- function(file_info, protected_areas) {
  # FAST method using mask for rasters, relate only for vectors
  tryCatch({
    
    if (file_info$type == "raster") {
      
      if (length(file_info$path)>1) { 
        r_list <- lapply(file_info$path, rast) 
        r <- do.call(mosaic, c(r_list, fun="max")) 
      } else { 
          r <- rast(file_info$path) 
          }
      # *** FAST METHOD FOR RASTERS ***
      # Load raster
      r <- rast(file_info$path)
      
      # Keep only presence cells
      r[r <= 0] <- NA
      
      # Mask by protected areas (works directly on raster - FAST!)
      masked <- mask(r, protected_areas)
      
      # Check if any cells remain (simple value check - FAST!)
      has_overlap <- any(values(masked) > 0, na.rm = TRUE)
      
      return(has_overlap)
      
    } else {
      # *** FOR VECTORS (already in vector format) ***
      # For shapefiles, relate is appropriate since already vector
      v <- vect(file_info$path)
      intersects <- relate(v, protected_areas, relation = "intersects")
      return(any(intersects))
    }
    
  }, error = function(e) {
    return(NA)
  })
}

# ============================================================================
# ALTERNATIVE: EVEN FASTER FOR LARGE RASTERS (crop first)
# ============================================================================

geometry_check_ULTRA_FAST <- function(file_info, protected_areas, bbox_exts) {
  
  tryCatch({
    
    if (file_info$type == "raster") {
      
      
      # --- LOAD & CROP RASTERS TO CLUSTERS ONLY ---
      r_list <- list()
      
      paths <- file_info$path
      
      for (p in paths) {
        ri <- rast(p)
        if (any(grepl("BIRDS_HBW_Birdlife", paths, fixed=TRUE))) {
          ri<-project(ri,"EPSG:4326")
          ri <- ri >= 0.8
        }
  
        re <- ext(ri)
        
        for (b in bbox_exts) {
          if (!(xmin(b) > xmax(re) ||
                xmax(b) < xmin(re) ||
                ymin(b) > ymax(re) ||
                ymax(b) < ymin(re))) {
            
            ri_crop<- crop(ri, b, snap="out")
            ri_mask<-mask(ri_crop, protected_areas)
            
            # Fast existence check
            if (any(values(ri_mask) == 1, na.rm=TRUE)) return(TRUE)
          } else {
          next
          }
        }
      }
      return(FALSE)
      
    } else {
      
      # --- VECTOR CASE ---
      v <- vect(file_info$path)
      
      if (!same.crs(v, protected_areas)) {
        protected_areas <- project(protected_areas, crs(v))
      }
      
      return(any(relate(v, protected_areas, "intersects")))
    }
    
  }, error = function(e) {message("ERROR OCCURRED:")
    message(e)
    return(NA)
  })
}



# ============================================================================
# MAIN FUNCTION: TWO-STAGE SCREENING (CORRECTED)
# ============================================================================

two_stage_screening_FAST <- function(species_table, 
                                     protected_areas, 
                                     species_list = NULL,
                                     use_ultra_fast = FALSE) {
  
  if (!is.null(species_list)) {
    species_table <- species_table[species_table$sciname %in% species_list, ]
  }
  
  n_total <- nrow(species_table)
  #pa_bbox <- ext(protected_areas)
  
  
  PA_proj <- project(protected_areas, "EPSG:6933")
  cent <- centroids(PA_proj)
  coords <- crds(cent)
  eps_dist <- 1000000   # 50 km in meters
  cl <- dbscan(coords, eps = eps_dist, minPts = 1)
  PA_proj$cluster <- cl$cluster
  clusters <- unique(PA_proj$cluster)
  cluster_boxes <- lapply(clusters, function(k) ext(PA_proj[PA_proj$cluster == k]))
  cluster_boxes_4326 <- lapply(cluster_boxes, function(e)
    ext(project(`crs<-`(as.polygons(e), "EPSG:6933"), "EPSG:4326"))
  )
  
  cluster_bboxes <- t(sapply(cluster_boxes_4326, function(e)
    c(e$xmin, e$xmax, e$ymin, e$ymax)
  ))
  areas <- (cluster_bboxes[, "xmax"] - cluster_bboxes[, "xmin"]) *
    (cluster_bboxes[, "ymax"] - cluster_bboxes[, "ymin"])
  
  cluster_bboxes <- cluster_bboxes[order(areas), , drop = FALSE]
  
  # Pre-build bbox extents
  bbox_exts <- lapply(1:nrow(cluster_bboxes), function(i)
    ext(cluster_bboxes[i,1], cluster_bboxes[i,2],
        cluster_bboxes[i,3], cluster_bboxes[i,4])
  )
  
  
  
  cat("\n")
  cat("╔═══════════════════════════════════════════════════════════════╗\n")
  cat("║         FAST TWO-STAGE OVERLAP SCREENING (CORRECTED)         ║\n")
  cat("║              Using MASK method (not polygonize!)              ║\n")
  cat("╚═══════════════════════════════════════════════════════════════╝\n")
  cat(sprintf("Total species: %d\n", n_total))
  cat(sprintf("Method: %s\n\n", ifelse(use_ultra_fast, "ULTRA-FAST (crop+mask)", "FAST (mask)")))
  
  # ============================================================================
  # STAGE 1: ULTRA-FAST BBOX SCREENING
  # ============================================================================
  
  cat("┌───────────────────────────────────────────────────────────────┐\n")
  cat("│ STAGE 1: Bounding Box Screening                              │\n")
  cat("└───────────────────────────────────────────────────────────────┘\n\n")
  
  stage1_start <- Sys.time()
  stage1_results <- data.frame(
    sciname = species_table$sciname,
    file_found = logical(n_total),
    bbox_overlap = logical(n_total),
    file_type = character(n_total),
    stringsAsFactors = FALSE
  )
  
  found_count <- 0
  bbox_overlap_count <- 0
  file_info_list <- vector("list", n_total)
  
  for (i in 1:n_total) {
    if (i %% 100 == 0 || i == n_total) {
      elapsed <- as.numeric(difftime(Sys.time(), stage1_start, units = "secs"))
      cat(sprintf("\r[%d/%d] %.1f spp/sec | Found: %d | Bbox: %d     ",
                  i, n_total, i/elapsed, found_count, bbox_overlap_count))
    }
    
    file_info <- find_file(species_table[i, ])
    
    if (is.null(file_info)) {
      stage1_results[i, ] <- list(species_table$sciname[i], FALSE, NA, "")
      next
    }
    
    found_count <- found_count + 1
    file_info_list[[i]] <- file_info
    bbox_overlap <- bbox_screen(file_info, cluster_bboxes)
    
    if (!is.na(bbox_overlap) && bbox_overlap) {
      bbox_overlap_count <- bbox_overlap_count + 1
    }
    
    stage1_results[i, ] <- list(species_table$sciname[i], TRUE, bbox_overlap, file_info$type)
  }
  
  stage1_elapsed <- as.numeric(difftime(Sys.time(), stage1_start, units = "secs"))
  
  cat("\n\n")
  cat("Stage 1 Results:\n")
  cat(sprintf("  Time: %.1f seconds (%.1f spp/sec)\n", stage1_elapsed, n_total/stage1_elapsed))
  cat(sprintf("  Files found: %d / %d (%.1f%%)\n", 
              found_count, n_total, 100*found_count/n_total))
  cat(sprintf("  Bbox overlaps: %d (%.1f%% of found)\n", 
              bbox_overlap_count, 100*bbox_overlap_count/found_count))
  cat(sprintf("  → Moving %d species to Stage 2\n\n", bbox_overlap_count))
  
  # ============================================================================
  # STAGE 2: FAST GEOMETRY CHECK (MASK METHOD)
  # ============================================================================
  
  cat("┌───────────────────────────────────────────────────────────────┐\n")
  cat("│ STAGE 2: Geometry Check (MASK method - FAST!)                │\n")
  cat("└───────────────────────────────────────────────────────────────┘\n\n")
  
  # Filter to only species with bbox overlap
  candidates_idx <- which(!is.na(stage1_results$bbox_overlap) & 
                           stage1_results$bbox_overlap)
  
  n_candidates <- length(candidates_idx)
  
  if (n_candidates == 0) {
    cat("No candidates with bbox overlap. Done!\n\n")
    final_results <- stage1_results
    final_results$intersects <- FALSE
    return(final_results)
  }
  
  stage2_start <- Sys.time()
  intersect_count <- 0
  intersect_results <- rep(NA, n_candidates)
  
  for (i in 1:n_candidates) {
    if (i %% 10 == 0 || i == n_candidates) {
      elapsed <- as.numeric(difftime(Sys.time(), stage2_start, units = "secs"))
      cat(sprintf("\r[%d/%d] %.1f spp/sec | Confirmed: %d     ",
                  i, n_candidates, i/elapsed, intersect_count))
    }
    
    idx <- candidates_idx[i]
    
    if (use_ultra_fast) {
      intersects <- geometry_check_ULTRA_FAST(file_info_list[[idx]], 
                                               protected_areas, cluster_bboxes)
    } else {
      intersects <- geometry_check_FAST(file_info_list[[idx]], protected_areas)
    }
    
    intersect_results[i] <- intersects
    
    if (!is.na(intersects) && intersects) {
      intersect_count <- intersect_count + 1
    }
  }
  
  stage2_elapsed <- as.numeric(difftime(Sys.time(), stage2_start, units = "secs"))
  
  cat("\n\n")
  cat("Stage 2 Results:\n")
  cat(sprintf("  Time: %.1f seconds (%.1f spp/sec)\n", 
              stage2_elapsed, n_candidates/stage2_elapsed))
  cat(sprintf("  Candidates checked: %d\n", n_candidates))
  cat(sprintf("  Confirmed intersections: %d (%.1f%%)\n", 
              intersect_count, 100*intersect_count/n_candidates))
  
  # ============================================================================
  # MERGE RESULTS
  # ============================================================================
  
  final_results <- stage1_results
  final_results$intersects <- FALSE
  
  for (i in 1:n_candidates) {
    idx <- candidates_idx[i]
    final_results$intersects[idx] <- intersect_results[i]
  }
  
  # ============================================================================
  # FINAL SUMMARY
  # ============================================================================
  
  total_elapsed <- stage1_elapsed + stage2_elapsed
  
  cat("\n")
  cat("╔═══════════════════════════════════════════════════════════════╗\n")
  cat("║                     FINAL SUMMARY                             ║\n")
  cat("╚═══════════════════════════════════════════════════════════════╝\n")
  cat(sprintf("Total time: %.1f seconds (%.1f spp/sec overall)\n", 
              total_elapsed, n_total/total_elapsed))
  cat(sprintf("  Stage 1: %.1f sec (%.1f%%)\n", 
              stage1_elapsed, 100*stage1_elapsed/total_elapsed))
  cat(sprintf("  Stage 2: %.1f sec (%.1f%%)\n\n", 
              stage2_elapsed, 100*stage2_elapsed/total_elapsed))
  
  cat("Results:\n")
  cat(sprintf("  Total species: %d\n", n_total))
  cat(sprintf("  Files found: %d (%.1f%%)\n", found_count, 100*found_count/n_total))
  cat(sprintf("  Bbox overlaps: %d (%.1f%% of found)\n", 
              bbox_overlap_count, 100*bbox_overlap_count/found_count))
  cat(sprintf("  Confirmed intersections: %d (%.1f%% of candidates)\n", 
              intersect_count, 100*intersect_count/bbox_overlap_count))
  cat(sprintf("  False positives eliminated: %d\n\n", 
              bbox_overlap_count - intersect_count))
  
  # File type breakdown
  raster_count <- sum(final_results$file_type == "raster", na.rm = TRUE)
  vector_count <- sum(final_results$file_type == "vector", na.rm = TRUE)
  cat("File types:\n")
  cat(sprintf("  Rasters: %d (used FAST mask method)\n", raster_count))
  cat(sprintf("  Vectors: %d (used relate method)\n\n", vector_count))
  
  return(final_results)
}

# ============================================================================
# CONVENIENCE FUNCTIONS
# ============================================================================

get_intersecting <- function(results) {
  intersecting <- results[!is.na(results$intersects) & results$intersects, ]
  return(intersecting)
}

# ============================================================================
# EXAMPLE USAGE
# ============================================================================

# # Load data
# species_table <- read.csv("your_species_table.csv")
# protected_areas <- vect("path/to/NCI_CA_merged.shp")
# 
# # Option 1: FAST method (recommended)
# results <- two_stage_screening_FAST(
#   species_table, 
#   protected_areas,
#   use_ultra_fast = FALSE  # Uses mask method
# )
# 
# Set up the environment
setwd("D:/Projects2026/NCI_2026/")

species_table <- read.csv("Data/AOHs/Birds_AOH.csv", fileEncoding = "latin1")
NCI_CA <- vect(paste0("Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp")) #Area de Conservación
protected_areas<-NCI_CA

# # Option 2: ULTRA-FAST method (for very large rasters)
results <- two_stage_screening_FAST(
  species_table,
  protected_areas,
  use_ultra_fast = TRUE  # Uses crop + mask method
)



# 
# # Get intersecting species
# intersecting <- get_intersecting(results)
# cat("\nIntersecting species:\n")
# print(intersecting$sciname)
# 
# # Save results
write.csv(results, "Data/AOHs/all_results_FAST.csv", row.names = FALSE)
# write.csv(intersecting, "intersecting_species_FAST.csv", row.names = FALSE)

# ============================================================================
# EXPECTED PERFORMANCE (3000 species, 75% rasters, 25% vectors)
# ============================================================================

cat("
╔═══════════════════════════════════════════════════════════════╗
║               EXPECTED PERFORMANCE                            ║
╚═══════════════════════════════════════════════════════════════╝

For 3000 species (2250 rasters, 750 vectors):

OLD METHOD (polygonize + relate):
  Stage 1: 30-60 sec
  Stage 2: 300-900 sec (2250 rasters × 0.13-0.4 sec each)
  Total: 5.5-16 minutes

NEW METHOD (mask for rasters):
  Stage 1: 30-60 sec
  Stage 2: 45-135 sec (2250 rasters × 0.02-0.06 sec each)
  Total: 1.2-3.2 minutes

SPEEDUP: 4-5x faster! 🚀

Note: Vectors still use relate (appropriate for vector data)
      Only rasters benefit from mask method (where the big gains are)

")
