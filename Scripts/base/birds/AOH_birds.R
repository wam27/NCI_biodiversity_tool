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

HBW_ALL_ENR <- vect("Data/Ranges/BIRDS_HBW_Birdlife/species/HBW_ALL_ENR.gpkg")      #Birds
HBW_ALL_ENR <- project(HBW_ALL_ENR, "EPSG:6933")

sp_list <- unique(HBW_ALL_ENR$sci_name)



results <- pblapply(sp_list, function(sp) {
  
  message("Processing: ", sp)
  
  sp_poly <- HBW_ALL_ENR[HBW_ALL_ENR$sci_name == sp, ]
  
  # Skip species with no polygons
  if (nrow(sp_poly) == 0) {
    return(data.frame(
      sciname = sp,
      EOO_km2 = NA,
      AOO_km2 = NA
    ))
  }
  
  # EOO / range area
  eoo_km2 <- sum(expanse(sp_poly, unit = "m")) / 1e6
  
  # AOO (IUCN 2×2 km grid)
  r <- rast(sp_poly, resolution = 2000)
  r <- rasterize(sp_poly, r, field = 1)
  
  aoo_km2 <- global(r, "sum", na.rm = TRUE)[1,1] * 4
  
  data.frame(
    sciname = sp,
    EOO_km2 = round(eoo_km2, 1),
    AOO_km2 = round(aoo_km2, 1)
  )
})

results_df <- do.call(rbind, results)

results_df2 <- results_df %>%
  mutate(
    genus = word(sciname, 1),
    species = word(sciname, 2),
    short_name = paste0(substr(genus, 1, 3), "_", species))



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
    
    results_df2$AOH_km2_L2[i] <- round(area_km2_total, 1)
    
  } else if (code %in% names(secondary_lookup) &&
             length(secondary_lookup[[code]])==1){
  
    r <- rast(secondary_lookup[[code]])
    
    # ---------- Standardized processing ----------
    
    # FAST AOH calculation (no polygonization)
    area_km2 <- global(cellSize(r, unit = "km") * r, "sum", na.rm = TRUE)[1,1]
    
    results_df2$AOH_km2_L2[i] <- round(area_km2, 1)
  
  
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



