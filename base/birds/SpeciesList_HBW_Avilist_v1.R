#..............................................................................
#..............................................................................

#########################  BIODIVERSITY TOOL  #################################

#..............................................................................
#..............................................................................

#This tool will show biodiversity indicators within protected areas in the 
#Tropical Andes. We will get info on species richness, biodiversity indicators, 
#and threats.

#GOAL
#Harmonize HBW ranges with Avilist checklist to work with both taxonomies
#For doing this, I do a direct scientific name and common name matching, and 
#finally a subspecies matching.

#At the end I extract ecological data from IUCN rredlist package to perform AOH
#analyses.


library(terra)
library(dplyr)
library(rredlist)
library(tictoc)


setwd("D:/Projects2026/NCI_2026/")

####
#### 1. LOAD DATA ####
####

#Get common names from HBW_BL global checklist
HBW_BL_Global <- read.csv("Data/Lists/List of Birds/HBW-Birdlife/HBW-BL_world_checklist/HBW_BirdLife_List of Birds_v_10.csv", encoding = "latin1")

#Get ranges in NCI conservation areas
HBW_ENR_NCI <- vect(paste0("Data/Ranges/BIRDS_HBW_Birdlife/species/Birds_ENR_NCI_CA.gpkg"))
HBW_ENR_NCI_df <- values(HBW_ENR_NCI)
HBW_ENR_NCI_df <- HBW_ENR_NCI_df %>% rename(Scientific.name = sci_name)           #### 2249 species

#Merge checklist and range databases
HBW_ENR_NCI_df <- HBW_ENR_NCI_df %>%
  left_join(HBW_BL_Global %>% select(Scientific.name, Common.name),
            by = "Scientific.name")

#Read Avibase checklist
Avilist <- read.csv("Data/Lists/List of Birds/AviList-v2025-11Jun-extended.csv", encoding = "latin1")
Avilist$Subspecies <- sub( "^([^ ]+) [^ ]+ ([^ ]+).*$", "\\1 \\2", Avilist$Scientific_name) #Get subspecies as species

####
#### 2. START FILTERING PROCESS ####
####

#Join ranges list to Avilist checklist by matching scientific or BL common name
Avilist_BL <- Avilist %>%
  mutate(
    match_sci   = Scientific_name %in% HBW_ENR_NCI_df$Scientific.name,
    match_common = English_name_BirdLife_v9 %in% HBW_ENR_NCI_df$Common.name
  ) %>%
  filter(match_sci | match_common) %>%
  left_join(
    HBW_ENR_NCI_df %>% 
      select(Common.name, Scientific.name) %>% 
      rename(Target_common = Common.name,
             Target_scientific = Scientific.name),
    by = c("English_name_BirdLife_v9" = "Target_common")
  ) %>%
  mutate(
    Scientific_name_BL = case_when(
      match_sci ~ Scientific_name,             
      match_common ~ Target_scientific,       
      TRUE ~ NA_character_
    )
  ) %>%
  select(-match_sci, -match_common, -Target_scientific)                           #### 2149 species      

#How many left?
targets_not_Avilist<- HBW_ENR_NCI_df %>% 
  filter(!Scientific.name %in% Avilist_BL$Scientific_name_BL)                     #### 100 species left     

#Match based on Avilist common name
Avilist_BL2<- Avilist %>% 
  filter(English_name_AviList %in% targets_not_Avilist$Common.name)               #### 13 species match based on Avilist common name

#Add BL sci name column to the new list
Avilist_BL2$Scientific_name_BL <- HBW_ENR_NCI_df$Scientific.name[
  match(Avilist_BL2$English_name_AviList, HBW_ENR_NCI_df$Common.name)
]

#How many left now?
targets_not_Avilist2<- targets_not_Avilist %>% 
  filter(!Common.name %in% Avilist_BL2$English_name_AviList)                      #### 87 species left     

#Filter based on subspecies and add them to a BL sci name column
Avilist_BL3<- Avilist %>% 
  filter(Subspecies %in% targets_not_Avilist2$Scientific.name)
Avilist_BL3$Scientific_name_BL <- Avilist_BL3$Subspecies                          #### 80 species match based on Avilist subspecies     

#Bind matching lists
Avilist_BL4<- rbind(Avilist_BL,Avilist_BL2,Avilist_BL3)                           #### 2242 species harmonized HBW and Avilist!!!

targets_not_Avilist3 <- targets_not_Avilist2 %>% 
  filter(!Scientific.name %in% Avilist_BL3$Subspecies)                            #### 7 species left that require manual filtering
####
#### 3. GET ECOLOGICAL DATA ####
####

#Elevation from IUCN rredlist R package

get_elevation <- dget("Scripts/base/get_elevation_iucn_v1.R")


# Inicializar todas las columnas nuevas primero
Avilist_BL4$min_elev <- NA
Avilist_BL4$max_elev <- NA
Avilist_BL4$systems <- NA
Avilist_BL4$category <- NA
Avilist_BL4$population_trend <- NA

tic()
# Aplicar a todas las filas
for (i in 1:nrow(Avilist_BL4)) {
  
  # Separar genus y species del nombre científico
  genus <- sub(" .*", "", Avilist_BL4$Scientific_name_BL[i])
  species <- sub(".* ", "", Avilist_BL4$Scientific_name_BL[i])
  
  tic(paste(i,Avilist_BL4$Scientific_name_BL[i]))
  
  if (i > 1) Sys.sleep(2)
  
  resultado <- get_elevation(genus, species)
  
  Avilist_BL4$min_elev[i] <- resultado$min_elev
  Avilist_BL4$max_elev[i] <- resultado$max_elev
  Avilist_BL4$systems[i] <- resultado$systems
  Avilist_BL4$category[i] <- resultado$category
  Avilist_BL4$population_trend[i] <- resultado$population_trend
  Avilist_BL4$restricted <- resultado$restricted
  
  toc()
}
toc()
#Get missing elevations from global Databases

#Rahbek, C., Fjeldså, J., Hosner, P., Sonne, J., Hansen, L.A., 2023. Global database on the elevational distribution of all the bird species of the world, Center for Macroecology, Evolution and Climate. Globe Institute, University of Copenhagen, Denmark.
Birds_elevation <- read.csv("Data/Lists/List of Birds/Elevation_data.csv", sep = ";")
#Şekercioğlu, Ç.H., Kittelberger, K.D., Mota, F.M.M. et al. BIRDBASE: A Global Dataset of Avian Biogeography, Conservation, Ecology and Life History Traits. Sci Data 12, 1558 (2025). https://doi.org/10.1038/s41597-025-05615-3
BIRDBASE <- read.csv("Data/Lists/List of Birds/BIRDBASE_v2025.csv")


# Identify species w/ both elevations as NAs
rows_NA <- is.na(Avilist_BL4$min_elev) & is.na(Avilist_BL4$max_elev)

for (i in which(rows_NA)) {
  
  spp <- Avilist_BL4$Scientific_name_BL[i]
  
  # Search matches
  matching <- BIRDBASE[BIRDBASE$HBW.BirdLife.International..v9.1. == spp,]
  
  if (nrow(matching) > 0) {
    Avilist_BL4$min_elev[i] <- matching$NormMin[1]
    Avilist_BL4$max_elev[i] <- matching$NormMax[1]
    cat("Replaced:",i, spp, "\n")
  }
}

# Replace remaining NAs with 0s
Avilist_BL4$min_elev[is.na(Avilist_BL4$min_elev)] <- 0
Avilist_BL4$max_elev[is.na(Avilist_BL4$max_elev)] <- 0

Avilist_BL4 <- Avilist_BL4 |>
  mutate(across(where(is.list), ~ sapply(., function(x) paste(x, collapse = "; "))))


#Save matching species
write.csv(Avilist_BL4,"Data/Lists/List of Birds/HBW_AVILIST_NCI_CA_2242.csv")


# Select only species + elevation fields from database A
# BIRDBASE2 <- BIRDBASE %>% 
#   select(HBW.BirdLife.International..v9.1., NormMin, NormMax)
# Avibase_BL4 <- Avilist_BL4 %>% 
#   left_join(BIRDBASE2, 
#             by = c("Scientific_name_BL" = "HBW.BirdLife.International..v9.1."))
