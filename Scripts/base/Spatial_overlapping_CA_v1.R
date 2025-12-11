#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

#########################  BIODIVERSITY TOOL ALL RANGES ########################

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

#### READ ME ####

#This tool will show biodiversity indicators within protected areas in the 
#Tropical Andes. We will get info on species richness, biodiversity indicators, 
#and threats.

### GOAL ###

#Merge ranges for all countries within each of the four taxonomic groups


#####################  A. GET SPECIES RANGES ###################################

library(tidyverse) # For data manipulation
library(terra) 

# Set up the environment
setwd("D:/Projects2026/NCI_2026/")


AMPH_IUCN_SPT_ALL <- vect("Data/Ranges/AMPHIBIANS_IUCN/IUCN_spatial_ALL.gpkg") #Amphibians 2505 ranges
AMPH_IUCN_SPT_ALL_ENR <- AMPH_IUCN_SPT_ALL[AMPH_IUCN_SPT_ALL$presence == 1 &
                                             AMPH_IUCN_SPT_ALL$origin == 1 &
                                             AMPH_IUCN_SPT_ALL$seasonal == 1]                     #2209 ranges
#Remove duplicates
AMPH_IUCN_SPT_ALL_ENR_clean<- aggregate(
  AMPH_IUCN_SPT_ALL_ENR,                            
  by="sci_name",
  fun= "first"
)                                                                                                 #2012 species     

writeVector(AMPH_IUCN_SPT_ALL_ENR_clean, paste0(data_wd,"/Ranges/AMPHIBIANS_IUCN/Amph_IUCN_spatial_ALL_ENR.gpkg"), overwrite=TRUE) #2209 ranges 2012 species

AMPH_IUCN_SPT_ALL_else<-AMPH_IUCN_SPT_ALL[!(AMPH_IUCN_SPT_ALL$presence == 1 &
                                              AMPH_IUCN_SPT_ALL$origin == 1 &
                                              AMPH_IUCN_SPT_ALL$seasonal == 1)]
writeVector(AMPH_IUCN_SPT_ALL_else, paste0(data_wd,"/Ranges/AMPHIBIANS_IUCN/IUCN_spatial_ALL_else.gpkg"), overwrite=TRUE) #296 ranges 269 species

#######################

HBW_ALL <- vect("Data/Ranges/BIRDS_HBW_Birdlife/species/HBW_BL_ALL.gpkg")      #Birds
HBW_ALL_ENR <- HBW_ALL[HBW_ALL$presence == 1 &
                         HBW_ALL$origin == 1 &
                         HBW_ALL$seasonal == 1]

#Remove duplicates
HBW_ALL_ENR_clean<- aggregate(
  HBW_ALL_ENR,                            
  by="sci_name",
  fun= "first"
)                                                                                      

writeVector(HBW_ALL_ENR_clean, "Data/Ranges/BIRDS_HBW_Birdlife/species/HBW_ALL_ENR.gpkg", overwrite=TRUE) #3319 species    

HBW_ALL_else<-HBW_ALL[!(HBW_ALL$presence == 1 &
                        HBW_ALL$origin == 1 &
                        HBW_ALL$seasonal == 1)]                                         

writeVector(HBW_ALL_else, "Data/Ranges/BIRDS_HBW_Birdlife/species/HBW_ALL_else.gpkg", overwrite=TRUE)  #1060 species

#######################

MDD_SPT_ALL <- vect(paste0(data_wd,"/Ranges/MAMMALS_MDD/MDD_ALL_spatial.gpkg"))            #Mammals

#######################

GARD_SPT_ALL <- vect(paste0(data_wd,"/Ranges/REPTILES_GARD1.7/GARD_spatial_ALL.gpkg"))         #Reptiles

#####################  B. GET NCI CONSERVATION AREAS ##############################

NCI_CA <- vect(paste0("Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp")) #Area de Conservacion
NCI_CA$CA_ID <- seq_len(nrow(NCI_CA))
NCI_CA_merged <- aggregate(NCI_CA)

#Filter ranges that intersect NCI_CA

#### 1. AMPHIBIANS ####
Amph_in_NCI_CA <- relate(AMPH_IUCN_SPT_ALL_ENR, NCI_CA_merged, relation="intersects")
Amph_in_NCI_CA2 <- AMPH_IUCN_SPT_ALL_ENR[Amph_in_NCI_CA]           #904 ranges // 813 ENR ranges // 91 else ranges
Amph_spp<- aggregate(Amph_in_NCI_CA2, by="sci_name", fun= "first") #857 amph species // 808 ENR amph species // 86 else amph species

writeVector(Amph_spp, paste0(data_wd,"/Ranges/AMPHIBIANS_IUCN/Amph_NCI_CA_ENR.gpkg"), overwrite=TRUE)



##
########### Get dataframe with species richness
##

inters_amph <- intersect(NCI_CA, AMPH_IUCN_SPT_ALL_else)

amph_pa_df <- inters_amph |>
  as.data.frame() |>
  select(CA_ID,Nombre_1,País,sci_name,presence,origin,seasonal,category)|>
  group_by(CA_ID) |>
  mutate(richness_in_PA = n_distinct(sci_name)) |>
  ungroup()

write.csv(amph_pa_df,paste0(data_wd,"/Lists/List of Amphibians/Amph_else_in_CA.csv"), fileEncoding = "latin1")


#### 2. BIRDS ####
Birds_in_NCI_CA <- relate(HBW_ALL_ENR, NCI_CA_merged, relation="intersects")
Birds_in_NCI_CA2 <- HBW_ALL_ENR[Birds_in_NCI_CA]                    #2795 ranges // 2323 ENR ranges // else 472 ranges
Bird_spp<- aggregate(Birds_in_NCI_CA2, by="sci_name", fun= "first") #2489 bird species  // 2249 ENR species //  385 else species

writeVector(Bird_spp, paste0(data_wd,"/Ranges/BIRDS_HBW_Birdlife/species/Birds_ENR_NCI_CA.gpkg"), overwrite=TRUE)

########### Get dataframe with species richness
inters_birds <- intersect(NCI_CA, HBW_ALL_ENR)

birds_pa_df <- inters_birds |>
  as.data.frame() |>
  select(CA_ID,Nombre_1,País,sci_name,presence,origin,seasonal)|>
  group_by(CA_ID) |>
  mutate(richness_in_PA = n_distinct(sci_name)) |>
  ungroup()

write.csv(birds_pa_df,paste0(data_wd,"/Lists/List of Birds/Birds_else_in_CA.csv"), fileEncoding = "latin1")

#### 3. MAMMALS ####
Mammals_in_NCI_CA <- relate(MDD_SPT_ALL, NCI_CA_merged, relation="intersects")
Mammals_in_NCI_CA2 <- MDD_SPT_ALL[Mammals_in_NCI_CA] # 815 mammal species

writeVector(Mammals_in_NCI_CA2, paste0(data_wd,"/Ranges/MAMMALS_MDD/Mammals_NCI_CA.gpkg"), overwrite=TRUE)

########### Get dataframe with species richness
inters_mammals <- intersect(NCI_CA, MDD_SPT_ALL)

mammals_pa_df <- inters_mammals |>
  as.data.frame() |>
  select(CA_ID,Nombre_1,País,sciname)|>
  group_by(CA_ID) |>
  mutate(richness_in_PA = n_distinct(sciname)) |>
  ungroup()

write.csv(mammals_pa_df,paste0(data_wd,"/Lists/List of Mammals/Mammals_in_CA.csv"), fileEncoding = "latin1")
 
#### 4. REPTILES ####
Reptiles_in_NCI_CA <- relate(GARD_SPT_ALL, NCI_CA_merged, relation="intersects")
Reptile_in_NCI_CA2 <- GARD_SPT_ALL[Reptiles_in_NCI_CA] # 755 reptile species

writeVector(Reptile_in_NCI_CA2, paste0(data_wd,"/Ranges/REPTILES_GARD1.7/Reptiles_NCI_CA.gpkg"), overwrite=TRUE)

########### Get dataframe with species richness
inters_reptiles <- intersect(NCI_CA, GARD_SPT_ALL)

reptiles_pa_df <- inters_reptiles |>
  as.data.frame() |>
  select(CA_ID,Nombre_1,País,binomial)|>
  group_by(CA_ID) |>
  mutate(richness_in_PA = n_distinct(binomial)) |>
  ungroup()

write.csv(reptiles_pa_df,paste0(data_wd,"/Lists/List of Reptiles/Reptiles_in_CA.csv"), fileEncoding = "latin1")




