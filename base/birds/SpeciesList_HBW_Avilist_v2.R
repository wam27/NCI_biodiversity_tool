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

HBW_ALL <- vect("Data/Ranges/BIRDS_HBW_Birdlife/species/HBW_SPAT_MCEPB_3473.gpkg")      #Birds
HBW_ALL_df<- values(HBW_ALL)
HBW_ALL_df_unique<-HBW_ALL_df%>%
  distinct(sci_name)

info_df<-HBW_ALL_df_unique

#Elevation from IUCN rredlist R package

get_elevation <- dget("Scripts/base/get_elevation_iucn_v1.R")


# Inicializar todas las columnas nuevas primero
info_df$sis_id<- NA
info_df$order<- NA
info_df$family<- NA
info_df$comm_name<- NA
info_df$min_elev <- NA
info_df$max_elev <- NA
info_df$systems <- NA
info_df$category <- NA
info_df$population_trend <- NA
info_df$habitats <- NA
info_df$migration <- NA
info_df$url <- NA

tic()
# Aplicar a todas las filas
for (i in 1:nrow(info_df)) {
  
  # Separar genus y species del nombre científico
  genus <- sub(" .*", "", info_df$sci_name[i])
  species <- sub(".* ", "", info_df$sci_name[i])
  
  tic(paste(i,info_df$sci_name[i]))
  
  if (i > 1) Sys.sleep(2)
  
  resultado <- get_elevation(genus, species)
  
  info_df$sis_id[i] <- resultado$sis_id
  info_df$order[i] <- resultado$order
  info_df$family[i] <- resultado$family
  info_df$comm_name[i] <- resultado$comm_name
  info_df$min_elev[i] <- resultado$min_elev
  info_df$max_elev[i] <- resultado$max_elev
  info_df$systems[i] <- resultado$systems
  info_df$category[i] <- resultado$category
  info_df$population_trend[i] <- resultado$population_trend
  info_df$habitats[i] <- resultado$habitats
  info_df$migration[i] <- resultado$migration
  info_df$url <-  resultado$url
  
  toc()
}
toc()

#Get common names from HBW_BL global checklist
HBW_BL_Global <- read.csv("Data/Lists/List of Birds/HBW-Birdlife/HBW-BL_world_checklist/HBW_BirdLife_List of Birds_v_10.csv", encoding = "latin1")

info_df2 <- info_df %>%
  left_join(HBW_BL_Global %>% select(Scientific.name, Common.name),
            by = c("sci_name"="Scientific.name"))

#Read Avibase checklist
Avilist <- read.csv("Data/Lists/List of Birds/AviList-v2025-11Jun-extended.csv", encoding = "latin1")
Avilist$Subspecies <- sub( "^([^ ]+) [^ ]+ ([^ ]+).*$", "\\1 \\2", Avilist$Scientific_name) #Get subspecies as species

#Join ranges list to Avilist checklist by matching scientific or BL common name
Avilist_BL <- Avilist %>%
  mutate(
    match_sci   = Scientific_name %in% info_df2$sci_name,
    match_common = English_name_BirdLife_v9 %in% info_df2$Common.name
  ) %>%
  filter(match_sci | match_common) %>%
  left_join(
    info_df2 %>% 
      select(Common.name, sci_name) %>% 
      rename(Target_common = Common.name,
             Target_scientific = sci_name),
    by = c("English_name_BirdLife_v9" = "Target_common")
  ) %>%
  mutate(
    Scientific_name_BL = case_when(
      match_sci ~ Scientific_name,             
      match_common ~ Target_scientific,       
      TRUE ~ NA_character_
    )
  ) %>%
  select(-match_sci, -match_common, -Target_scientific)                            #3418



#How many left?
targets_not_Avilist<- info_df2 %>% 
  filter(!sci_name %in% Avilist_BL$Scientific_name_BL)                             #### 151 species left     

#Match based on Avilist common name
Avilist_BL2<- Avilist %>% 
  filter(English_name_AviList %in% targets_not_Avilist$Common.name)               #### 16 species match based on Avilist common name

#Add BL sci name column to the new list
Avilist_BL2$Scientific_name_BL <- info_df2$sci_name[
  match(Avilist_BL2$English_name_AviList, info_df2$Common.name)
]

#How many left now?
targets_not_Avilist2<- targets_not_Avilist %>% 
  filter(!Common.name %in% Avilist_BL2$English_name_AviList)                      #### 135 species left     

#Filter based on subspecies and add them to a BL sci name column
Avilist_BL3<- Avilist %>% 
  filter(Subspecies %in% targets_not_Avilist2$sci_name)
Avilist_BL3$Scientific_name_BL <- Avilist_BL3$Subspecies                          #### 126 species match based on Avilist subspecies     

#Bind matching lists
Avilist_BL4<- rbind(Avilist_BL,Avilist_BL2,Avilist_BL3)                           #### 3560 species harmonized HBW and Avilist!!!

Avilist_BL5 <- Avilist_BL4%>%
  left_join(info_df2,by= c("Scientific_name_BL"="sci_name"))

targets_not_Avilist3 <- targets_not_Avilist2 %>% 
  filter(!sci_name %in% Avilist_BL3$Subspecies)                            #### 9 species left that require manual filtering


####
#### 3. GET ECOLOGICAL DATA ####
####


#Şekercioğlu, Ç.H., Kittelberger, K.D., Mota, F.M.M. et al. BIRDBASE: A Global Dataset of Avian Biogeography, Conservation, Ecology and Life History Traits. Sci Data 12, 1558 (2025). https://doi.org/10.1038/s41597-025-05615-3
BIRDBASE <- read.csv("Data/Lists/List of Birds/BIRDBASE_v2025.csv", encoding = "latin1")

#Merging to Birdbase
HBW_ALL_MCEPB_FULL <- Avilist_BL5%>%
  left_join(BIRDBASE,by= c("Scientific_name_BL"="HBW.BirdLife.International..v9.1."))

# Identify species w/ both elevations as NAs
rows_NA <- is.na(HBW_ALL_MCEPB_FULL$min_elev) & is.na(HBW_ALL_MCEPB_FULL$max_elev)

for (i in which(rows_NA)) {
  
  spp <- HBW_ALL_MCEPB_FULL$Scientific_name_BL[i]
  
  # Search matches
  matching <- BIRDBASE[BIRDBASE$HBW.BirdLife.International..v9.1. == spp,]
  
  if (nrow(matching) > 0) {
    HBW_ALL_MCEPB_FULL$min_elev[i] <- matching$NormMin[1]
    HBW_ALL_MCEPB_FULL$max_elev[i] <- matching$NormMax[1]
    cat("Replaced:",i, spp, "\n")
  }
}


# Replace remaining NAs with 0s
HBW_ALL_MCEPB_FULL$min_elev[is.na(HBW_ALL_MCEPB_FULL$min_elev)] <- 0
HBW_ALL_MCEPB_FULL$max_elev[is.na(HBW_ALL_MCEPB_FULL$max_elev)] <- 0


#Save matching species
HBW_ALL_MCEPB_FULL <- HBW_ALL_MCEPB_FULL |>
  mutate(across(where(is.list), ~ sapply(., function(x) paste(x, collapse = "; "))))
write.csv(HBW_ALL_MCEPB_FULL,"Data/Lists/List of Birds/HBW_AVILIST_MCEPB_3560.csv")

