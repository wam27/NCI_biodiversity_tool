library(terra)
library(stringr)
library(dbscan)

# Set up the environment
setwd("D:/Projects2026/NCI_2026/")

# -------- FOLDER 1 (polygons) --------
f1_dir <- "Data/AOHs/Huang_2021/myapp/data/Polygons/Species AOH"
f1_files <- list.files(f1_dir, pattern="\\.shp$", full.names=TRUE)

# -------- FOLDER 2 --------
f2_dir <- "D:/Projects2026/NCI_2026/Data/AOHs/Birds_713_Carrillo-Restrepo_2025/6_AOH_Maps/6_AOH_Maps"
f2_files <- list.files(f2_dir, pattern="\\.tif$", full.names=TRUE)

# -------- FOLDER 3 --------
f3_mig  <- list.files("Data/AOHs/Lumbierres_2022/Birds/migratory",
                      pattern="\\.tif$", recursive=TRUE, full.names=TRUE)
f3_non  <- list.files("Data/AOHs/Lumbierres_2022/Birds/non_migratory",
                      pattern="\\.tif$", recursive=TRUE, full.names=TRUE)

# -------- FOLDER 4 --------
f4_dir <- "Data/Ranges/BIRDS_HBW_Birdlife/area-habitat"
f4_files <- list.files(f4_dir, pattern="\\.tif$", full.names=TRUE)


#-------------------------------------------------------------------
#-------------------------------------------------------------------


find_species_AOH <- function(row) {
  
  sp_short <- row$short_name      # Aeg_ridgwayi
  sp_std   <- row$sciname2        # Aegolius_ridgwayi
  sid      <- row$sis_id
  
  # ---------- 1. HUANG POLYGON ----------
  f <- f1_files[str_detect(f1_files, paste0(sp_short, "_poly\\.shp$"))]
  if (length(f) > 0) return(list(type="vector", path=f[1]))
  
  # ---------- 2. CARRILLO RASTER ----------
  f <- f2_files[str_detect(f2_files, paste0(sp_std, "_AOH"))]
  if (length(f) > 0) return(list(type="raster", path=f[1]))
  
  # ---------- 3. LUMBIERRES ----------
  # Migratory (B/R only)
  f_mig <- f3_mig[str_detect(basename(f3_mig), paste0("^", sp_std, "_[BR]\\.tif$"))]
  if (length(f_mig) > 0) return(list(type="raster_multi", path=f_mig))
  
  # Non-migratory
  f_non <- f3_non[str_detect(basename(f3_non), paste0("^", sp_std, "\\.tif$"))]
  if (length(f_non) > 0) return(list(type="raster", path=f_non[1]))
  
  # ---------- 4. BIRDLIFE / HBW ----------
  pattern <- paste0("FRC_", sid, "_(Resident|Breeding)")
  f <- f4_files[str_detect(f4_files, pattern)]
  if (length(f) > 0) return(list(type="raster_multi", path=f))
  
  return(NULL)
}



#-------------------------------------------------------------------
#-------------------------------------------------------------------
#-------------------------------------------------------------------
#-------------------------------------------------------------------


#Conservation areas
NCI_CA <- vect(paste0("Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp")) #Area de Conservación
NCI_CA$CA_ID <- seq_len(nrow(NCI_CA))
NCI_CA_merged <- aggregate(NCI_CA)


results_df2<-read.csv("Data/AOHs/Birds_AOH.csv", fileEncoding = "latin1")


PA <- vect("Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp")


PA_proj <- project(PA, "EPSG:6933")
cent <- centroids(PA_proj)
coords <- crds(cent)
eps_dist <- 1000000   # 50 km in meters
cl <- dbscan(coords, eps = eps_dist, minPts = 1)
PA_proj$cluster <- cl$cluster


clusters <- unique(PA_proj$cluster)

cluster_boxes <- lapply(clusters, function(k) ext(PA_proj[PA_proj$cluster == k]))

cluster_bbox_proj <- lapply(cluster_boxes, function(e) {
  p <- as.polygons(e)
  crs(p) <- crs(PA_proj)
  p
})

cluster_bbox_proj <- do.call(rbind, cluster_bbox_proj)
cluster_bbox_proj$cluster <- clusters

writeVector(cluster_bbox_proj, paste0("Data/Protected_Areas/NCI_CA/cluster.gpkg"), overwrite=TRUE)



found_species <- c()
results_df2$Overlap_NCI <- NA

terraOptions(threads = parallel::detectCores())

nci_ext <- ext(NCI_CA_merged)

for (i in seq_len(nrow(results_df2))) {
  
  row <- results_df2[i, ]
  
  info <- find_species_AOH(row)
  
  # ---------- Species not found ----------
  if (is.null(info)) {
    results_df2$Overlap_NCI[i] <- "M"
    cat("Missing:", row$sciname, "\n")
    next
  }
  
  cat("Processing:", row$sciname, "\n")
  
  # ================= VECTOR CASE =================
  if (info$type == "vector") {
    
    v <- vect(info$path)
    
    # Extent filter
    if (!relate(ext(v), nci_ext, "intersects")) {
      results_df2$Overlap_NCI[i] <- "N"
      next
    }
    
    # Direct vector intersection
    if (relate(v, NCI_CA_merged, "intersects")) {
      results_df2$Overlap_NCI[i] <- "Y"
    } else {
      results_df2$Overlap_NCI[i] <- "N"
    }
    
    next
  }
  
  # ================= RASTER CASE =================
  
  if (info$type == "raster") {
    r <- rast(info$path)
  }
  
  if (info$type == "raster_multi") {
    r_list <- lapply(info$path, rast)
    r <- do.call(mosaic, c(r_list, fun="max"))
  }
  
  # Level 1: extent filter
  if (!relate(ext(r), nci_ext, "intersects")) {
    results_df2$Overlap_NCI[i] <- "N"
    next
  }
  
  # Level 2: extract test (no temp raster creation)
  
  # Streamed overlap check (memory-safe)
  has_overlap_fast <- function(r, polys) {
    
    polys <- project(polys, crs(r))
    
    # Quick reject: bounding boxes do not overlap
    if (!relate(ext(r), ext(polys), "intersects")) return(FALSE)
    
    bs <- blocks(r)
    readStart(r)
    on.exit(readStop(r))
    
    for (i in 1:bs$n) {
      
      vals <- readValues(r, row=bs$row[i], nrows=bs$nrows[i], mat=FALSE)
      if (all(is.na(vals))) next
      
      # Identify cells with presence
      idx <- which(vals == 1)
      if (length(idx) == 0) next
      
      # Convert only those cell numbers to spatial points
      cell_numbers <- cellFromRowCol(r,
                                     row = rep(bs$row[i]:(bs$row[i]+bs$nrows[i]-1), each=ncol(r)),
                                     col = rep(1:ncol(r), bs$nrows[i]))
      
      pts <- xyFromCell(r, cell_numbers[idx])
      pts_vect <- vect(pts, crs=crs(r))
      
      # Spatial test only on presence cells
      if (any(relate(pts_vect, polys, "intersects"))) return(TRUE)
    }
    
    return(FALSE)
  }
  
  
  
  results_df2$Overlap_NCI[i] <-
    ifelse(has_overlap_fast(r, NCI_CA_merged), "Y", "N")
  
  
}


Bird_spp <- data.frame(sci_name = unique(found_species))
