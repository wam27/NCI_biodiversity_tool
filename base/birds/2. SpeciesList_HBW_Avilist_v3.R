#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

#########################  BIODIVERSITY TOOL  #################################

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

#THIS IS THE SECOND PART on a series of instances for the NCI Biodiversity Tool project.
#This tool will show biodiversity indicators within protected areas in the 
#Tropical Andes. We will get info on species richness, biodiversity indicators, 
#and threats.


#...............................................................................
#................... BIRDS  ....................................................
#...............................................................................

#GOAL
#Get ecological data from IUCN rredlist package.
#Harmonize HBW ranges with Avilist checklist to work with both taxonomies
#For doing this, I do a direct scientific name and common name matching, and 
#finally a subspecies matching.

#At the end I extract ecological data from BIRDBASE


library(terra)
library(dplyr)
library(rredlist)
library(tictoc)


setwd("Z:/NCI_2026")
source("Scripts/Git/NCI_biodiversity_tool/base/functions_iucn.R")
source("Scripts/Git/NCI_biodiversity_tool/base/birds/harmonize3.R")

####
#### 1. LOAD DATA ####
####

HBW_ALL <- vect("Data/Ranges/BIRDS_HBW_Birdlife/species/HBW_SPAT_MCEPB_3473.gpkg")      #Birds

HBW_ALL_eq  <- project(HBW_ALL, "EPSG:6933")

# 2. Compute polygon areas ONCE
areas <- expanse(HBW_ALL_eq, unit = "m")

HBW_ALL_eq$range_area_km2 <- data.frame(
  sci_name = HBW_ALL_eq$sci_name,
  area_m2  = areas
) |>
  dplyr::group_by(sci_name) |>
  dplyr::mutate(range_area = round(sum(area_m2) / 1e6, 1)) |>
  dplyr::ungroup() |>
  dplyr::pull(range_area)


HBW_ALL_df<- values(HBW_ALL_eq)
#HBW_ALL_df_unique<-HBW_ALL_df%>%
#  distinct(sci_name, .keep_all = TRUE)

info_df<-HBW_ALL_df

#######
#Get dat from IUCN

results_df   <- run_iucn_batch(info_df)


# ── Load data ──────────────────────────────────────────────────────────────────
HBW_BL_Global <- read.csv(
  "Data/Lists/List of Birds/HBW-Birdlife/HBW-BL_world_checklist/HBW_BirdLife_List of Birds_v_10.csv",
  encoding = "latin1"
)

Avilist_raw <- read.csv(
  "Data/Lists/List of Birds/AviList-v2025-11Jun-extended.csv",
  encoding = "latin1"
)

# ── Prepare Avilist ────────────────────────────────────────────────────────────
Avilist_sel <- Avilist_raw %>%
  mutate(
    Subspecies = sub("^([^ ]+) [^ ]+ ([^ ]+).*$", "\\1 \\2", Scientific_name)
  ) %>%
  select(
    Family_English_name,
    Scientific_name,
    English_name_BirdLife_v9,
    
    English_name_AviList,
    Subspecies,
    Species_code_Cornell_Lab,
    BirdLife_DataZone_URL,
    Birds_of_the_World_URL,
    AvibaseID
  )

# ── Add HBW common names to results ───────────────────────────────────────────
info_df2 <- results_df %>%
  left_join(
    HBW_BL_Global %>% select(Scientific.name, Common.name),
    by = c("sci_name" = "Scientific.name")
  )

# ── Manual BOW corrections for the 9 unmatched species ────────────────────────
bow_corrections <- tibble(
  sci_name     = c("Herpsilochmus scapularis", "Bubulcus ibis",
                   "Hylatomus fuscipennis", "Tangara flava",
                   "Phaeomyias tumbezana", "Pipraeidea darwinii",
                   "Tangara fulvicervix", "Accipiter gentilis",
                   "Leucolia wagneri"),
  sci_name_BOW = c("Herpsilochmus frater", "Ardea ibis",
                   "Dryocopus lineatus fuscipennis", "Stilpnia cayana",
                   "Nesotriccus tumbezanus", "Rauenia bonariensis darwinii",
                   "Chalcothraupis ruficervix", "Astur atricapillus",
                   "Ramosomyia viridifrons wagneri")
)

# ── Single-pass matching with priority order ───────────────────────────────────
# Priority: 1) subspecies  2) scientific name  3) BL common name
#           4) AviList common name  5) BOW correction


# ── Run ────────────────────────────────────────────────────────────────────────
HBW_Avilist <- harmonize_taxonomy(info_df2, Avilist_sel, bow_corrections)


HBW_Avilist <- HBW_Avilist %>%
  mutate(
    Species_code_Cornell_Lab = case_when(
      # Only act on truly empty cells (NA or blank string)
      !is.na(Species_code_Cornell_Lab) & Species_code_Cornell_Lab != "" ~ Species_code_Cornell_Lab,
      # Extract code from URL: text between last "/" and end
      !is.na(Birds_of_the_World_URL) & Birds_of_the_World_URL != "" ~
        sub(".*/bow/species/([^/]+)/?.*", "\\1", Birds_of_the_World_URL),
      TRUE ~ Species_code_Cornell_Lab
    )
  )

manual_codes <- c(
  "Pteroglossus erythropygius" = "pamara1",
  "Piaya cayana"               = "squcuc1",
  "Oxyura jamaicensis"         = "rudduc",
  "Pterodroma cervicalis"      = "whnpet",
  "Pyrrhura subandina"         = "paipar1",
  "Setophaga petechia"         = "manwar1",
  "Asthenes huancavelicae"     = "patcan1"
)

HBW_Avilist <- HBW_Avilist %>%
  mutate(
    Species_code_Cornell_Lab = if_else(
      Scientific_name %in% names(manual_codes),
      manual_codes[Scientific_name],
      Species_code_Cornell_Lab
    )
  )

HBW_Avilist <- HBW_Avilist %>%
  mutate(
    eBird_URL = if_else(
      !is.na(Species_code_Cornell_Lab) & Species_code_Cornell_Lab != "",
      paste0("https://ebird.org/species/", Species_code_Cornell_Lab),
      NA_character_
    )
  ) %>%
  relocate(eBird_URL, .after = Species_code_Cornell_Lab)

###########################################################
####
#### 3. GET ECOLOGICAL DATA ####
####


#Şekercioğlu, Ç.H., Kittelberger, K.D., Mota, F.M.M. et al. BIRDBASE: A Global Dataset of Avian Biogeography, Conservation, Ecology and Life History Traits. Sci Data 12, 1558 (2025). https://doi.org/10.1038/s41597-025-05615-3
BIRDBASE <- read.csv("Data/Lists/List of Birds/BIRDBASE_v2025.csv", encoding = "latin1")

#Merging to Birdbase
HBW_ALL_MCEPB_FULL <- HBW_Avilist%>%
  left_join(BIRDBASE,by= c("sci_name"="HBW.BirdLife.International..v9.1."))

# Identify species w/ both elevations as NAs
rows_NA <- is.na(HBW_ALL_MCEPB_FULL$min_elev) & is.na(HBW_ALL_MCEPB_FULL$max_elev)

for (i in which(rows_NA)) {
  
  spp <- HBW_ALL_MCEPB_FULL$sci_name[i]
  
  # Search matches
  matching <- BIRDBASE[BIRDBASE$HBW.BirdLife.International..v9.1. == spp,]
  
  if (nrow(matching) > 0) {
    HBW_ALL_MCEPB_FULL$min_elev[i] <- matching$NormMin[1]
    HBW_ALL_MCEPB_FULL$max_elev[i] <- matching$NormMax[1]
    cat("Replaced:",i, spp, "\n")
  }
}


# Replace remaining NAs with 0s
HBW_ALL_MCEPB_FULL[is.na(HBW_ALL_MCEPB_FULL$min_elev)] <- 0
HBW_ALL_MCEPB_FULL$max_elev[is.na(HBW_ALL_MCEPB_FULL$max_elev)] <- 0


HBW_ALL_MCEPB_FULL2<-HBW_ALL_MCEPB_FULL%>%
  select(-id, -sisid, -presence, -origin,
       -seasonal, -source, -compiler, -data_sens, -sens_comm,
       -dist_comm, -tax_comm, -generalisd, -citation, -yrcompiled,
       -yrmodified, -version)

# HBW_ALL_MCEPB_FULL3<-HBW_ALL_df%>%
#   left_join(HBW_ALL_MCEPB_FULL2, by="sci_name")


#Save matching species
HBW_ALL_MCEPB_FULL3 <- HBW_ALL_MCEPB_FULL2 |>
  mutate(across(where(is.list), ~ sapply(., function(x) paste(x, collapse = "; "))))
write.csv(HBW_ALL_MCEPB_FULL3,"Data/Lists/List of Birds/HBW_AVILIST_MCEPB_3473_v2.csv")

