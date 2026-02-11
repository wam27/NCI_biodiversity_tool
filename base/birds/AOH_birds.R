#GET AOHs FROM PUBLISHED SOURCES


library(tidyverse) # For data manipulation
library(terra)
library(dplyr)
library(stringr)
library(pbapply)
library(rredlist)
library(tictoc)

# Set up the environment
setwd("D:/Projects2026/NCI_2026/")

HBW_ALL_MCEPB <- vect("Data/Ranges/BIRDS_HBW_Birdlife/species/HBW_SPAT_MCEPB_3473.gpkg")      #Birds
HBW_ALL_MCEPB_eq  <- project(HBW_ALL_MCEPB, "EPSG:6933")

HBW_ALL_MCEPB_df<- read.csv("Data/Lists/List of Birds/HBW_AVILIST_MCEPB_3473.csv")

# 2. Compute polygon areas ONCE
HBW_ALL_MCEPB_eq$area_m2 <- expanse(HBW_ALL_MCEPB_eq, unit="m")

areas <- expanse(HBW_ALL_MCEPB_eq, unit="m")

results_df <- data.frame(
  sci_name = HBW_ALL_MCEPB_eq$sci_name,
 # seasonal = HBW_ALL_MCEPB_eq$seasonal,
  area_m2 = areas
) |>
  dplyr::group_by(sci_name) |> #dplyr::group_by(sci_name,seasonal) |>
  dplyr::summarise(Area_km2 = round(sum(area_m2)/1e6,1))

write.csv(results_df,"Data/AOHs/Birds_Areas_seasonal.csv")

### add sci name columns

results_df2 <- results_df %>%
  mutate(
    genus = word(sci_name, 1),
    species = word(sci_name, 2),
    short_name = paste0(substr(genus, 1, 3), "_", species),
    sciname2 = paste0(genus, "_", species)
    )



############
#############################
####################################

###########
#HUANG2021
#############


results_df2$AOH_km2_H <- NA_real_
range_dir<-"Data/AOHs/Huang_2021/myapp/data/Polygons/Species AOH"

for (i in seq_len(nrow(results_df2))) {
  
  code <- results_df2$short_name[i]
  
  f <- file.path(range_dir, paste0(code, "_poly.shp"))
  
  cat("Processing:", code, "\n")
  
  # If file does not exist, skip
  if (!file.exists(f)) {
    cat("  Missing file\n")
    next
  }
  
  # Load polygon
  sp_poly <- vect(f)
  
  # Reproject to equal-area
  sp_poly <- project(sp_poly, "EPSG:6933")
  
  # Compute true polygon area
  area_km2 <- sum(expanse(sp_poly, unit = "m"), na.rm = TRUE) / 1e6
  
  # Store result
  results_df2$AOH_km2_H[i] <- round(area_km2, 1)
}

sum(!is.na(results_df2$AOH_km2_H))


#############
####################
###############################

###########
#CARRILLO-RESTREPO
#############

results_df2 <- results_df2 %>%
  mutate(
    genus = word(sciname, 1),
    species = word(sciname, 2),
    sciname2 = paste0(genus, "_", species))

results_df2$AOH_km2_RC <- NA_real_
range_dir2<-"Data/AOHs/Birds_713_Carrillo-Restrepo_2025/6_AOH_Maps/6_AOH_Maps"

for (i in seq_len(nrow(results_df2))) {
  
  code <- results_df2$sciname2[i]
  f <- file.path(range_dir2, paste0(code, "_AOH.tif"))
  
  cat("Processing:", code, "\n")
  
  if (!file.exists(f)) {
    cat("  Missing file\n")
    next
  }
  
  # Load raster
  r <- rast(f)
  
  # Reproject to equal-area (mandatory)
  r <- project(r, "EPSG:6933")
  
  # Convert to presence / absence (defensive)
  r <- r > 0
  
  polys <- as.polygons(r, dissolve = TRUE, values = TRUE, na.rm = TRUE)
  
  
  # Compute true polygon area
  area_km2 <- sum(expanse(polys, unit = "m"), na.rm = TRUE) / 1e6
  
  # Store result
  results_df2$AOH_km2_RC[i] <- round(area_km2, 1)
  
}


sum(!is.na(results_df2$AOH_km2_RC))


write.csv(results_df2,"Data/AOHs/Birds_AOH.csv")




#############
####################
###############################

###########
#IUCN AOHs
#############
results_df2<-read.csv("Data/AOHs/Birds_AOH.csv", fileEncoding = "latin1")

results_df2$sis_id <- NA

for (i in 1:nrow(results_df2)) {
  
  # Separar genus y species del nombre científico
  genus <- sub(" .*", "", results_df2$sciname[i])
  species <- sub(".* ", "", results_df2$sciname[i])
  
  tic(paste(i,results_df2$sciname[i]))
  
  if (i > 1) Sys.sleep(2)
  
  resultado <- rl_species(genus, species)
  
  results_df2$sis_id[i] <- resultado$taxon$sis_id[1]
  
  toc()
}
toc()
write.csv(results_df2,"Data/AOHs/Birds_AOH.csv")

#########################

results_df2<-read.csv("Data/AOHs/Birds_AOH.csv", fileEncoding = "latin1")

range_dir2<-"Data/Ranges/BIRDS_HBW_Birdlife/area-habitat"
results_df2$AOH_km2_IUCN<-NA_real_

for (i in seq_len(nrow(results_df2))) {
  
  code <- results_df2$sis_id[i]
  f <- file.path(range_dir2, paste0("FRC_",code, "_Resident.tif"))
  
  cat("Processing:", results_df2$sciname[i], "\n")
  
  if (!file.exists(f)) {
    f <- file.path(range_dir2, paste0("FRC_",code, "_Breeding.tif"))
  }
  
  if (!file.exists(f)) {
    cat("  Missing file\n")
    next
  }
  
  
  # Load raster
  r <- rast(f)
  
  # Reproject to equal-area (mandatory)
  r <- project(r, "EPSG:6933")
  
  # Convert to presence / absence (defensive)
  r <- ifel(r >= 0.8, 1, NA)
  
  polys <- as.polygons(r, dissolve = TRUE, values = TRUE, na.rm = TRUE)
  
  
  # Compute true polygon area
  area_km2 <- sum(expanse(polys, unit = "m"), na.rm = TRUE) / 1e6
  
  # Store result
  results_df2$AOH_km2_IUCN[i] <- round(area_km2, 1)
  
}


sum(!is.na(results_df2$AOH_km2_IUCN))

write.csv(results_df2,"Data/AOHs/Birds_AOH.csv")
###########################


# Folder 1: single AOH rasters
dir_primary <- "Data/AOHs/Lumbierres_2022/Birds/non_migratory"

primary_files <- list.files(
  dir_primary,
  pattern = "\\.tif$",
  recursive = TRUE,
  full.names = TRUE
)

primary_lookup <- setNames(
  primary_files,
  tools::file_path_sans_ext(basename(primary_files))
)

# Folder 2: B / R rasters
dir_secondary <- "Data/AOHs/Lumbierres_2022/Birds/migratory"

secondary_files <- list.files(
  dir_secondary,
  pattern = "_[BR]\\.tif$",
  recursive = TRUE,
  full.names = TRUE
)

# Extract species name (remove _B / _R)
secondary_species <- sub("_[BR]$", "", tools::file_path_sans_ext(basename(secondary_files)))

secondary_lookup <- split(secondary_files, secondary_species)



results_df2<-read.csv("Data/AOHs/Birds_AOH.csv", fileEncoding = "latin1")

results_df2$AOH_km2_L2 <- NA_real_

for (i in seq_len(nrow(results_df2))) {
  
  code <- results_df2$sciname2[i]
  cat("Processing:", code, "\n")
  
  has_primary <- code %in% names(primary_lookup)
  
  # ---------- CASE 1: primary folder ----------
  if (has_primary && file.exists(primary_lookup[code])) {
    
    r <- rast(primary_lookup[[code]])
    
    # ---------- Standardized processing ----------

    
    # FAST AOH calculation (no polygonization)
    area_km2 <- global(cellSize(r, unit = "km") * r, "sum", na.rm = TRUE)[1,1]
    
    results_df2$AOH_km2_L2[i] <- round(area_km2, 1)
    
    # ---------- CASE 2: fallback to B/R ----------
  } else if (code %in% names(secondary_lookup) &&
    length(secondary_lookup[[code]])==2){
    
    r_list <- lapply(secondary_lookup[[code]], rast)
    
    # ---------- Standardized processing ----------
    
    r1 <- r_list[[1]]
    
    
    # FAST AOH calculation (no polygonization)
    area_km2_1 <- global(cellSize(r1, unit = "km") * r1, "sum", na.rm = TRUE)[1,1]
    
    
    # ---------- Standardized processing ----------
    
    r2 <- r_list[[2]]
    
    # FAST AOH calculation (no polygonization)
    area_km2_2 <- global(cellSize(r2, unit = "km") * r2, "sum", na.rm = TRUE)[1,1]
    
    
    area_km2_total<-area_km2_1+area_km2_2
    
    results_df2$AOH_km2_L[i] <- round(area_km2_total, 1)
    
  } else if (code %in% names(secondary_lookup) &&
             length(secondary_lookup[[code]])==1){
  
    r <- rast(secondary_lookup[[code]])
    
    # ---------- Standardized processing ----------
    
    # FAST AOH calculation (no polygonization)
    area_km2 <- global(cellSize(r, unit = "km") * r, "sum", na.rm = TRUE)[1,1]
    
    results_df2$AOH_km2_L[i] <- round(area_km2, 1)
  
  
  }else {
    cat("  Missing both primary and B/R files\n")
    next
  }
}


results_df2<-results_df2%>%
  select(-AOH_km2_L)

write.csv(results_df2,"Data/AOHs/Birds_AOH.csv")








###########################

sr_spp<- results_df2%>%
  filter(EOO_km2<=100000)




###########################################################
###########################################################
###########################################################
library(purrr)

#Get IUCN id for every species

species_vec <- unique(results_df2$sci_name)

results_df2 <- results_df2 %>%
  left_join(HBW_ALL_MCEPB_df %>% select(sci_name, sis_id), by = "sci_name")

### GETTING AOHs BY SOURCE


EA_CRS <- "EPSG:6933"

# Pre-allocate outputs
results_df2$AOH_km2_H     <- NA_real_
results_df2$AOH_km2_RC    <- NA_real_
results_df2$AOH_km2_IUCN  <- NA_real_
results_df2$AOH_km2_L    <- NA_real_


# Huang polygons
dir_H <- "Data/AOHs/Huang_2021/myapp/data/Polygons/Species AOH"
H_files <- list.files(dir_H, "_poly\\.shp$", full.names=TRUE)
H_lookup <- setNames(H_files, sub("_poly\\.shp$","",basename(H_files)))

# Carrillo rasters
dir_RC <- "Data/AOHs/Birds_713_Carrillo-Restrepo_2025/6_AOH_Maps/6_AOH_Maps"
RC_files <- list.files(dir_RC, "_AOH\\.tif$", full.names=TRUE)
RC_lookup <- setNames(RC_files, sub("_AOH\\.tif$","",basename(RC_files)))

# IUCN rasters
dir_IUCN <- "Data/Ranges/BIRDS_HBW_Birdlife/area-habitat"

# Lumbierres
dir_L1 <- "Data/AOHs/Lumbierres_2022/Birds/non_migratory"
dir_L2 <- "Data/AOHs/Lumbierres_2022/Birds/migratory"

L1_files <- list.files(dir_L1, "\\.tif$", recursive =TRUE, full.names=TRUE)
L1_lookup <- setNames(L1_files, tools::file_path_sans_ext(basename(L1_files)))

L2_files <- list.files(dir_L2, "_[BNR]\\.tif$", recursive=TRUE, full.names=TRUE)
L2_lookup <- split(L2_files, sub("_[BNR]$", "", tools::file_path_sans_ext(basename(L2_files))))


for (i in seq_len(nrow(results_df2))) {
  
  sp  <- results_df2$short_name[i]
  sp2 <- results_df2$sciname2[i]
  sis <- results_df2$sis_id[i]
  
  cat("Processing:", results_df2$sci_name[i], "\n")
  
  ### ---------------- HUANG (VECTOR) ----------------
  if (sp %in% names(H_lookup)) {
    v <- vect(H_lookup[[sp]])
    if (crs(v) != EA_CRS) v <- project(v, EA_CRS)
    results_df2$AOH_km2_H[i] <- round(sum(expanse(v,"m"))/1e6,1)
  }
  
  ### ---------------- CARRILLO (RASTER) ----------------
  if (sp2 %in% names(RC_lookup)) {
    r <- rast(RC_lookup[[sp2]])
    if (crs(r) != EA_CRS) r <- project(r, EA_CRS)
    r <- r > 0
    results_df2$AOH_km2_RC[i] <-
      global(cellSize(r, unit="km") * r, "sum", na.rm=TRUE)[1,1]
  }
  
  ### ---------------- IUCN (UNION OF SEASONAL RASTERS) ----------------
  if (!is.na(sis)) {
    
    seasons <- c("Resident", "Breeding", "Nonbreeding")
    files   <- file.path(dir_IUCN, paste0("FRC_", sis, "_", seasons, ".tif"))
    files   <- files[file.exists(files)]
    
    if (length(files) > 0) {
      
      r_list <- lapply(files, function(f) {
        r <- rast(f)
        if (crs(r) != EA_CRS) r <- project(r, EA_CRS, method="near")
        r >= 0.8
      })
      
      # ---------- ALIGN GRIDS ----------
      template <- r_list[[1]]
      r_list <- lapply(r_list, function(r) {
        if (!compareGeom(r, template, stopOnError=FALSE))
          r <- resample(r, template, method="near")
        r
      })
      
      # ---------- UNION ----------
      r_union <- app(rast(r_list), max, na.rm=TRUE)
      
      # ---------- AREA ----------
      results_df2$AOH_km2_IUCN[i] <-
        global(cellSize(r_union, unit="km") * r_union, "sum", na.rm=TRUE)[1,1]
    }
  }
  
  
  ### ---------------- LUMBIERRES (UNION) ----------------
  files2 <- NULL
  
  # Case 1: single non-migratory raster
  if (sp2 %in% names(L1_lookup)) {
    files2 <- file.path(dir_L1, L1_lookup[[sp2]])
  }
  
  # Case 2: migratory (B/N/R or one of them)
  if (sp2 %in% names(L2_lookup)) {
    files2 <- file.path(dir_L2, L2_lookup[[sp2]])
  }
  
  if (!is.null(files2) && any(file.exists(files2))) {
    
    files2 <- files2[file.exists(files2)]
    
    r_list2 <- lapply(files2, function(f) {
      r2 <- rast(f)
      if (crs(r2) != EA_CRS) r2 <- project(r2, EA_CRS, method="near")
      r2 > 0   # ensure binary
    })
    
    # ---------- ALIGN GRIDS ----------
    template2 <- r_list2[[1]]
    r_list2 <- lapply(r_list2, function(r2) {
      if (!compareGeom(r2, template2, stopOnError=FALSE))
        r2 <- resample(r2, template2, method="near")
      r2
    })
    
    # ---------- UNION ----------
    r_union2 <- app(rast(r_list2), max, na.rm=TRUE)
    
    # ---------- AREA ----------
    results_df2$AOH_km2_L[i] <-
      global(cellSize(r_union2, unit="km") * r_union2, "sum", na.rm=TRUE)[1,1]
  }
}





#_______________________________________________________
#_______________________________________________________
#.....................................................




for (i in seq_len(nrow(results_df2))) {
  
  sp  <- results_df2$short_name[i]
  sp2 <- results_df2$sciname2[i]
  sis <- results_df2$sis_id[i]
  
  cat("Processing:", results_df2$sci_name[i], "\n")
  
  ### ---------------- HUANG (VECTOR) ----------------
  if (sp %in% names(H_lookup)) {
    v <- vect(H_lookup[[sp]])
    if (crs(v) != EA_CRS) v <- project(v, EA_CRS)
    results_df2$AOH_km2_H[i] <- round(sum(expanse(v,"m"))/1e6,1)
  }
  
  ### ---------------- CARRILLO (RASTER) ----------------
  if (sp2 %in% names(RC_lookup)) {
    r <- rast(RC_lookup[[sp2]])
    if (crs(r) != EA_CRS) r <- project(r, EA_CRS)
    r <- r > 0
    results_df2$AOH_km2_RC[i] <-
      global(cellSize(r,unit="km") * r, "sum", na.rm=TRUE)[1,1]
  }
  
  ### ---------------- IUCN (LIKE LUMBIERRES LOGIC) ----------------
  if (!is.na(sis)) {
    
    seasons <- c("Resident", "Breeding", "Nonbreeding")
    files   <- file.path(dir_IUCN, paste0("FRC_", sis, "_", seasons, ".tif"))
    files   <- files[file.exists(files)]
    
    if (length(files) > 0) {
      
      results_df2$AOH_km2_IUCN[i] <- sum(sapply(files, function(f) {
        
        r <- rast(f)
        
        # Ensure equal-area CRS only if needed
        if (crs(r) != EA_CRS) r <- project(r, EA_CRS, method="near")
        
        # IUCN suitability threshold
        r <- r >= 0.8
        
        # Fast cell-area method (same as Lumbierres)
        global(cellSize(r, unit="km") * r, "sum", na.rm=TRUE)[1,1]
        
      }))
    }
  }
  
  
  ### ---------------- LUMBIERRES ----------------
  if (sp2 %in% names(L1_lookup)) {
    r <- rast(L1_lookup[[sp2]])
    results_df2$AOH_km2_L2[i] <-
      global(cellSize(r,unit="km") * r, "sum", na.rm=TRUE)[1,1]
    
  } else if (sp2 %in% names(L2_lookup)) {
    rs <- lapply(L2_lookup[[sp2]], rast)
    results_df2$AOH_km2_L2[i] <-
      sum(sapply(rs, \(r) global(cellSize(r,unit="km") * r, "sum", na.rm=TRUE)[1,1]))
  }
}



