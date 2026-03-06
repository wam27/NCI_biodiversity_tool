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


setwd("D:/Projects2026/NCI_2026/")
source("Scripts/Git/NCI_biodiversity_tool/base/functions_iucn.R")

####
#### 1. LOAD DATA ####
####

HBW_ALL <- vect("Data/Ranges/BIRDS_HBW_Birdlife/species/HBW_SPAT_MCEPB_3473.gpkg")      #Birds
HBW_ALL_df<- values(HBW_ALL)
HBW_ALL_df_unique<-HBW_ALL_df%>%
  distinct(sci_name, .keep_all = TRUE)

info_df<-HBW_ALL_df_unique

#######


results_df   <- run_iucn_batch(info_df)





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
info_df$endemic <- NA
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
  info_df$endemic[i] <- resultado$endemic
  info_df$population_trend[i] <- resultado$population_trend
  info_df$habitats[i] <- resultado$habitats
  info_df$migration[i] <- resultado$migration
  info_df$url[i] <-  resultado$url
  
  toc()
}
toc()


#__________________________________________________________________
#__________________________________________________________________


#Get common names from HBW_BL global checklist
HBW_BL_Global <- read.csv("Data/Lists/List of Birds/HBW-Birdlife/HBW-BL_world_checklist/HBW_BirdLife_List of Birds_v_10.csv", encoding = "latin1")

info_df2 <- info_df %>%
  left_join(HBW_BL_Global %>% select(Scientific.name, Common.name),
            by = c("sci_name"="Scientific.name"))

#Read Avibase checklist
Avilist <- read.csv("Data/Lists/List of Birds/AviList-v2025-11Jun-extended.csv", encoding = "latin1")
Avilist$Subspecies <- sub( "^([^ ]+) [^ ]+ ([^ ]+).*$", "\\1 \\2", Avilist$Scientific_name) #Get subspecies as species
Avilist_sel <- Avilist %>%
  select(
    Scientific_name,
    English_name_BirdLife_v9,
    English_name_AviList,
    Subspecies,
    Species_code_Cornell_Lab,
    BirdLife_DataZone_URL,
    Birds_of_the_World_URL,
    AvibaseID
  )
##################
#______________________________________________________

#Join ranges list to Avilist checklist by matching scientific or BL common name
HBW_Avilist <- info_df2 %>%
  mutate(
    match_sci   = sci_name %in% Avilist_sel$Scientific_name,
    match_common = Common.name  %in% Avilist_sel$English_name_BirdLife_v9
  ) %>%
  filter(match_sci | match_common) %>%
  left_join(
    Avilist_sel,
    by = c("Common.name" = "English_name_BirdLife_v9")
  ) %>%
  mutate(
    Scientific_name = case_when(
      match_sci ~ sci_name,             
      match_common ~ Scientific_name,       
      TRUE ~ NA_character_
    )
  ) %>%
  select(-match_sci, -match_common) %>%
  mutate(English_name_BirdLife_v9=Common.name)                                      #3326 spp

#______________________________________________________


#How many left?
targets_not_Avilist<- info_df2 %>% 
  filter(!sci_name %in% HBW_Avilist$sci_name)                                     #### 147 species left     

#Match based on Avilist common name
HBW_Avilist2<- targets_not_Avilist %>% 
  filter(Common.name %in% Avilist_sel$English_name_AviList)                        #### 16 species match based on Avilist common name

#Add BL sci name column to the new list
HBW_Avilist2 <- HBW_Avilist2 %>%
  left_join(
    Avilist_sel,
    by = c("Common.name" = "English_name_AviList")
  ) %>%
  mutate(English_name_AviList = Common.name)

#How many left now?
targets_not_Avilist2<- targets_not_Avilist %>% 
  filter(!Common.name %in% Avilist_sel$English_name_AviList)                      #### 131 species left     

#Filter based on subspecies and add them to a BL sci name column
HBW_Avilist3<- targets_not_Avilist2 %>% 
  filter(sci_name %in% Avilist_sel$Subspecies)

HBW_Avilist3 <- HBW_Avilist3 %>%
  left_join(
    Avilist_sel,
    by = c("sci_name" = "Subspecies")
  ) %>%
  mutate(Subspecies = sci_name)                                                   #### 122 species match based on Avilist subspecies     

                                                                               #### 3464 species harmonized HBW and Avilist!!!

targets_not_Avilist3 <- targets_not_Avilist2 %>% 
  filter(!sci_name %in% HBW_Avilist3$Subspecies)                            #### 9 species left that require manual filtering

#Getting names from BOW Cornell Lab
sci_name2<- c("Herpsilochmus frater",
              "Ardea ibis",
              "Dryocopus lineatus fuscipennis",
              "Stilpnia cayana",
              "Nesotriccus tumbezanus",
              "Rauenia bonariensis darwinii",
              "Chalcothraupis ruficervix",
              "Astur atricapillus",
              "Ramosomyia viridifrons wagneri"
              )

targets_not_Avilist3$sci_name_BOW<-sci_name2

HBW_Avilist4<- targets_not_Avilist3 %>% 
  filter(sci_name_BOW %in% Avilist_sel$Scientific_name)

HBW_Avilist4 <- HBW_Avilist4 %>%
  left_join(
    Avilist_sel,
    by = c("sci_name_BOW" = "Scientific_name")
  ) %>%
  rename(Scientific_name=sci_name_BOW)  



#Bind matching lists
HBW_Avilist5 <- dplyr::bind_rows(
  HBW_Avilist,
  HBW_Avilist2,
  HBW_Avilist3,
  HBW_Avilist4
)                                                                                   ### 3473 fully harmonized list

####
#### 3. GET ECOLOGICAL DATA ####
####


#Şekercioğlu, Ç.H., Kittelberger, K.D., Mota, F.M.M. et al. BIRDBASE: A Global Dataset of Avian Biogeography, Conservation, Ecology and Life History Traits. Sci Data 12, 1558 (2025). https://doi.org/10.1038/s41597-025-05615-3
BIRDBASE <- read.csv("Data/Lists/List of Birds/BIRDBASE_v2025.csv", encoding = "latin1")

#Merging to Birdbase
HBW_ALL_MCEPB_FULL <- HBW_Avilist5%>%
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
HBW_ALL_MCEPB_FULL$min_elev[is.na(HBW_ALL_MCEPB_FULL$min_elev)] <- 0
HBW_ALL_MCEPB_FULL$max_elev[is.na(HBW_ALL_MCEPB_FULL$max_elev)] <- 0


#Save matching species
HBW_ALL_MCEPB_FULL <- HBW_ALL_MCEPB_FULL |>
  mutate(across(where(is.list), ~ sapply(., function(x) paste(x, collapse = "; "))))
write.csv(HBW_ALL_MCEPB_FULL,"Data/Lists/List of Birds/HBW_AVILIST_MCEPB_3473.csv")

