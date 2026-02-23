#GET AOHs FROM PUBLISHED SOURCES


library(tidyverse) # For data manipulation
library(terra)
library(dplyr)
library(stringr)
library(pbapply)
library(rredlist)
library(tictoc)
library(purrr)

# Set up the environment
setwd("D:/Projects2026/NCI_2026/")

HBW_ALL_MCEPB <- vect("Data/Ranges/BIRDS_HBW_Birdlife/species/HBW_SPAT_MCEPB_ENM_3441.gpkg")      #Birds
HBW_ALL_MCEPB_eq  <- project(HBW_ALL_MCEPB, "EPSG:6933")

HBW_ALL_MCEPB_df<- read.csv("Data/Lists/List of Birds/HBW_AVILIST_MCEPB_3473.csv")

# 2. Compute polygon areas ONCE
areas <- expanse(HBW_ALL_MCEPB_eq, unit="m")

results_df <- data.frame(
  sci_name = HBW_ALL_MCEPB_eq$sci_name,
 # seasonal = HBW_ALL_MCEPB_eq$seasonal,
  area_m2 = areas
) |>
  dplyr::group_by(sci_name) |> #dplyr::group_by(sci_name,seasonal) |> #
  dplyr::summarise(Area_km2 = round(sum(area_m2)/1e6,1))



########################################################

rrestricted <- sum(results_df$Area_km2<=50000)

#Get species full list for ENM
HBW_ENM_MCEPB <- results_df %>%
  left_join(HBW_ALL_MCEPB_df, by="sci_name")

#Get species full list
HBW_ALL_NCI_df<- read.csv("Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/BOTW_MCEPB_3473.csv", fileEncoding = 'latin1')
HBW_ALL_NCI_df_unique <- data.frame(sci_name=unique(HBW_ALL_NCI_df$sci_name))

HBW_MCEPB<- read.csv("Data/Lists/List of Birds/HBW-Birdlife/HBW_MCEPB_3570.csv", fileEncoding = 'latin1')

HBW_AOI <- HBW_ALL_NCI_df_unique %>%
  left_join(HBW_ALL_MCEPB_df, by="sci_name") %>%
  left_join(results_df, by="sci_name") %>%
  left_join(HBW_MCEPB, by="sci_name")

# Quick overview of categories represented
IUCN_table <- table(HBW_AOI$category, useNA = "ifany")

sum(IUCN_table[1],IUCN_table[2],IUCN_table[5])

rrestricted2 <- sum(HBW_AOI$Area_km2<=50000)

df_endemic <- HBW_AOI %>%
  filter(str_detect(Observations, regex("endemic", ignore_case = TRUE)))

write.csv(results_df,"Data/AOHs/Birds_Areas_3441.csv")


##############################################################




### add sci name columns

results_df2 <- results_df %>%
  mutate(
    genus = word(sci_name, 1),
    species = word(sci_name, 2),
    short_name = paste0(substr(genus, 1, 3), "_", species),
    sciname2 = paste0(genus, "_", species)
  )



###########################################################
###########################################################
###########################################################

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
    results_df2$AOH_km2_L[i] <-
      expanse(r, unit="km", zones=NULL)[[2]]
    
  } else if (sp2 %in% names(L2_lookup)) {
    rs <- lapply(L2_lookup[[sp2]], rast)
    results_df2$AOH_km2_L[i] <-
      sum(sapply(rs, \(r) expanse(r, unit="km", zones=NULL)[[2]]))
  }
  
  write.csv(results_df2,"Data/AOHs/Birds_ENM_AOH.csv")
  
}



