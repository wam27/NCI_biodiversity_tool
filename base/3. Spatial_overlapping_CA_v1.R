#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

#########################  BIODIVERSITY TOOL ALL RANGES ########################

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

#### READ ME ####

##THIS IS THE THIRD PART on a series of instances for the NCI Biodiversity Tool project.
#This tool will show biodiversity indicators within protected areas in the 
#Tropical Andes. We will get info on species richness, biodiversity indicators, 
#and threats.

### GOAL ###

#Merge ranges for all countries within each of the four taxonomic groups


library(tidyverse) # For data manipulation
library(terra) 
library(dplyr)
library(stringr)
library(tictoc)
# Set up the environment
setwd("D:/Projects2026/NCI_2026/")


#####################  B. GET NCI CONSERVATION AREAS AND PROGRAMS ##############################

#Conservation areas
NCI_CA <- vect(paste0("Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp")) #Area de Conservación
NCI_CA$CA_ID <- seq_len(nrow(NCI_CA))
NCI_CA_merged <- aggregate(NCI_CA)

#Programs
NCI_Pm<-  vect(paste0("Data/Protected_Areas/Programas/Mosaicos/Mosaicos.shp"))
NCI_Pm$CA_ID <- seq_len(nrow(NCI_Pm))

NCI_PSm<-  vect(paste0("Data/Protected_Areas/Programas/Supermosaicos/Supermosaicos.shp"))
NCI_PSm$CA_ID <- seq_len(nrow(NCI_PSm))





#______________________________________________________________________________
#---------------------------- AMPHIBIANS -------------------------------------------
#______________________________________________________________________________



AMPH_IUCN_SPT_ALL <- vect("Data/Ranges/AMPHIBIANS_IUCN/IUCN_spatial_ALL.gpkg")     #Amphibians 2505 ranges
AMPH_IUCN_SPT_ALL_ENR <- AMPH_IUCN_SPT_ALL[AMPH_IUCN_SPT_ALL$presence == 1 &
                                             AMPH_IUCN_SPT_ALL$origin == 1 &
                                             AMPH_IUCN_SPT_ALL$seasonal == 1]      #2209 ranges
#Remove duplicates
AMPH_IUCN_SPT_ALL_ENR_clean<- aggregate(
  AMPH_IUCN_SPT_ALL_ENR,                            
  by="sci_name",
  fun= "first"
)                                                                                  #2012 species     

writeVector(AMPH_IUCN_SPT_ALL_ENR_clean, paste0(data_wd,"/Ranges/AMPHIBIANS_IUCN/Amph_IUCN_spatial_ALL_ENR.gpkg"), overwrite=TRUE) #2209 ranges 2012 species

AMPH_IUCN_SPT_ALL_else<-AMPH_IUCN_SPT_ALL[!(AMPH_IUCN_SPT_ALL$presence == 1 &
                                              AMPH_IUCN_SPT_ALL$origin == 1 &
                                              AMPH_IUCN_SPT_ALL$seasonal == 1)]
writeVector(AMPH_IUCN_SPT_ALL_else, 
            paste0(data_wd,
                   "/Ranges/AMPHIBIANS_IUCN/IUCN_spatial_ALL_else.gpkg"), 
            overwrite=TRUE)                                                          #296 ranges 269 species



Amph_in_NCI_CA <- relate(AMPH_IUCN_SPT_ALL_ENR, NCI_CA_merged, relation="intersects")
Amph_in_NCI_CA2 <- AMPH_IUCN_SPT_ALL_ENR[Amph_in_NCI_CA]           #904 ranges // 813 ENR ranges // 91 else ranges
Amph_spp<- aggregate(Amph_in_NCI_CA2, by="sci_name", fun= "first") #857 amph species // 808 ENR amph species // 86 else amph species

writeVector(Amph_spp, paste0(data_wd,"/Ranges/AMPHIBIANS_IUCN/Amph_NCI_CA_ENR.gpkg"), overwrite=TRUE)


########### 1.1. Get dataframe with species richness for CA ##############

inters_amph <- intersect(NCI_CA, AMPH_IUCN_SPT_ALL_else)

amph_pa_df <- inters_amph |>
  as.data.frame() |>
  select(CA_ID,Nombre_1,País,sci_name,presence,origin,seasonal,category)|>
  group_by(CA_ID) |>
  mutate(richness_in_PA = n_distinct(sci_name)) |>
  ungroup()

write.csv(amph_pa_df,paste0(data_wd,"/Lists/List of Amphibians/Amph_else_in_CA.csv"), fileEncoding = "latin1")

########### 1.2. Get dataframe with species richness for Pm ##############

inters_amph_pm <- intersect(NCI_Pm, AMPH_IUCN_SPT_ALL_ENR)

amph_pm_df <- inters_amph_pm |>
  as.data.frame() |>
  select(CA_ID,Nombre,Tipo,sci_name,Area_ha,presence,origin,seasonal,category)|>
  group_by(CA_ID) |>
  mutate(richness_in_Pm = n_distinct(sci_name)) |>
  ungroup()

write.csv(amph_pm_df,"Data/Lists/List of Amphibians/Amph_in_Pm.csv", fileEncoding = "latin1")

########### 1.3. Get dataframe with species richness for Psm ##############

inters_amph_psm <- intersect(NCI_PSm, AMPH_IUCN_SPT_ALL_ENR)

amph_psm_df <- inters_amph_psm |>
  as.data.frame() |>
  select(CA_ID,Nombre,Tipo,sci_name,Area_ha,presence,origin,seasonal,category)|>
  group_by(CA_ID) |>
  mutate(richness_in_Psm = n_distinct(sci_name)) |>
  ungroup()

write.csv(amph_psm_df,paste0("Data/Lists/List of Amphibians/Amph_in_Psm.csv"), fileEncoding = "latin1")




#<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<

#..............................................................................

#>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>



#______________________________________________________________________________
#---------------------------- BIRDS -------------------------------------------
#______________________________________________________________________________

####  1. FILTER BY SELECTED ESPECIES
HBW_ALL <- vect(
  "Data/Ranges/BIRDS_HBW_Birdlife/species/HBW_SPAT_MCEPB_3473.gpkg"
  )                                                                                #Birds  #4700 ranges for 3473 species
#Filter Extant, Native, and Migratory species only
HBW_ALL_ENM <- HBW_ALL[HBW_ALL$presence == 1 &
                         HBW_ALL$origin == 1 &
                        HBW_ALL$seasonal == 1]

writeVector(HBW_ALL_ENM, 
            "Data/Ranges/BIRDS_HBW_Birdlife/species/HBW_SPAT_MCEPB_ENM_3441.gpkg", 
            overwrite=TRUE) #3441 species    

#Filter anything else
HBW_ALL_else<-HBW_ALL[!(HBW_ALL$presence == 1 &
                        HBW_ALL$origin == 1 &
                          HBW_ALL$seasonal <= 3)]                                         

writeVector(HBW_ALL_else, "Data/Ranges/BIRDS_HBW_Birdlife/species/HBW_SPAT_MCEPB_else_494.gpkg", overwrite=TRUE)  #494 species

#### 2. COUNT RANGES AND SPECIES PER CONSERVATION AREAS
Birds_in_NCI_CA <- relate(HBW_ALL_else, NCI_CA_merged, relation="intersects")
Birds_in_NCI_CA2 <- HBW_ALL_else[Birds_in_NCI_CA]                                   #2797 ranges // 2647 ENM ranges // else 150 ranges
length(unique(Birds_in_NCI_CA2$sci_name))                                           #2491 bird species  // 2466 ENM species //  138 else species

writeVector(Birds_in_NCI_CA2, paste0("Data/Ranges/BIRDS_HBW_Birdlife/species/Birds__NCI_CA.gpkg"), overwrite=TRUE)

#### 2.1. Get dataframe with species richness in CA
inters_birds <- intersect(NCI_CA, HBW_ALL_ENM)


birds_pa_df <- inters_birds |>
  as.data.frame() |>
  select(CA_ID,Nombre_1,País,sci_name)|>
  group_by(CA_ID) |>
  mutate(richness_in_PA = n_distinct(sci_name)) |>
  ungroup()

write.csv(birds_pa_df,paste0("Data/Lists/List of Birds/Birds_ENM_CA_2466.csv"), fileEncoding = "latin1")

#### 2.2. Get dataframe with species richness in Pm
inters_birds_pm <- intersect(NCI_Pm, HBW_ALL_ENM)

birds_pm_df <- inters_birds_pm |>
  as.data.frame() |>
  select(CA_ID,Nombre,Tipo,Area_ha,sci_name)|>
  group_by(CA_ID) |>
  mutate(richness_in_Pm = n_distinct(sci_name)) |>
  ungroup()

write.csv(birds_pm_df,paste0("Data/Lists/List of Birds/Birds_ENM_Pm_1829.csv"), fileEncoding = "latin1")

#### 2.3. Get dataframe with species richness in Psm
inters_birds_psm <- intersect(NCI_PSm, HBW_ALL_ENM)

birds_psm_df <- inters_birds_psm |>
  as.data.frame() |>
  select(CA_ID,Nombre,Tipo,Area_ha,sci_name)|>
  group_by(CA_ID) |>
  mutate(richness_in_Psm = n_distinct(sci_name)) |>
  ungroup()

write.csv(birds_psm_df,paste0("Data/Lists/List of Birds/Birds_ENM_Psm_1399.csv"), fileEncoding = "latin1")




#<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<

#..............................................................................

#>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>




#______________________________________________________________________________
#---------------------------- MAMMALS -----------------------------------------
#______________________________________________________________________________


#######################

MDD_SPT_ALL <- vect("Data/Ranges/MAMMALS_MDD/MDD_ALL_spatial.gpkg")            #Mammals
MDD_SPT_ALL_df<-values(MDD_SPT_ALL)



Mammals_in_NCI_CA <- relate(MDD_SPT_ALL, NCI_CA_merged, relation="intersects")
Mammals_in_NCI_CA2 <- MDD_SPT_ALL[Mammals_in_NCI_CA] # 815 mammal species

writeVector(Mammals_in_NCI_CA2, paste0(data_wd,"/Ranges/MAMMALS_MDD/Mammals_NCI_CA.gpkg"), overwrite=TRUE)

########### 3.1. Get dataframe with species richness in CA ###########
inters_mammals <- intersect(NCI_CA, MDD_SPT_ALL)

mammals_pa_df <- inters_mammals |>
  as.data.frame() |>
  select(CA_ID,Nombre_1,País,sciname)|>
  group_by(CA_ID) |>
  mutate(richness_in_PA = n_distinct(sciname)) |>
  ungroup()

write.csv(mammals_pa_df,paste0(data_wd,"/Lists/List of Mammals/Mammals_in_CA.csv"), fileEncoding = "latin1")

########### 3.2. Get dataframe with species richness in Pm ###########
inters_mammals_pm <- intersect(NCI_Pm, MDD_SPT_ALL)

mammals_pm_df <- inters_mammals_pm |>
  as.data.frame() |>
  select(CA_ID, Nombre, Tipo, Area_ha, sciname, family)|>
  group_by(CA_ID) |>
  mutate(richness_in_Pm = n_distinct(sciname)) |>
  ungroup()

write.csv(mammals_pm_df,paste0("Data/Lists/List of Mammals/Mammals_in_Pm.csv"), fileEncoding = "latin1")

########### 3.3. Get dataframe with species richness in PSm ###########
inters_mammals_psm <- intersect(NCI_PSm, MDD_SPT_ALL)

mammals_psm_df <- inters_mammals_psm |>
  as.data.frame() |>
  select(CA_ID, Nombre, Tipo, Area_ha, sciname, family)|>
  group_by(CA_ID) |>
  mutate(richness_in_Psm = n_distinct(sciname)) |>
  ungroup()

write.csv(mammals_psm_df,paste0("Data/Lists/List of Mammals/Mammals_in_Psm.csv"), fileEncoding = "latin1")




#######################

GARD_SPT_ALL <- vect(paste0("Data/Ranges/REPTILES_GARD1.7/GARD_spatial_ALL.gpkg"))         #Reptiles

#### 4. REPTILES ####
Reptiles_in_NCI_CA <- relate(GARD_SPT_ALL, NCI_CA_merged, relation="intersects")
Reptile_in_NCI_CA2 <- GARD_SPT_ALL[Reptiles_in_NCI_CA] # 755 reptile species

writeVector(Reptile_in_NCI_CA2, paste0(data_wd,"/Ranges/REPTILES_GARD1.7/Reptiles_NCI_CA.gpkg"), overwrite=TRUE)

########### 4.1. Get dataframe with species richness in CA ###########
inters_reptiles <- intersect(NCI_CA, GARD_SPT_ALL)

reptiles_pa_df <- inters_reptiles |>
  as.data.frame() |>
  select(CA_ID,Nombre_1,País,binomial)|>
  group_by(CA_ID) |>
  mutate(richness_in_PA = n_distinct(binomial)) |>
  ungroup()

write.csv(reptiles_pa_df,paste0(data_wd,"/Lists/List of Reptiles/Reptiles_in_CA.csv"), fileEncoding = "latin1")


########### 4.2. Get dataframe with species richness in Pm ###########
inters_reptiles_pm <- intersect(NCI_Pm, GARD_SPT_ALL)

reptiles_pm_df <- inters_reptiles_pm |>
  as.data.frame() |>
  select(CA_ID,Nombre, Tipo, Area_ha,binomial, family)|>
  group_by(CA_ID) |>
  mutate(richness_in_Pm = n_distinct(binomial)) |>
  ungroup()

write.csv(reptiles_pm_df,paste0("Data/Lists/List of Reptiles/Reptiles_in_Pm.csv"), fileEncoding = "latin1")

########### 4.3. Get dataframe with species richness in Pm ###########
inters_reptiles_psm <- intersect(NCI_PSm, GARD_SPT_ALL)

reptiles_psm_df <- inters_reptiles_psm |>
  as.data.frame() |>
  select(CA_ID,Nombre, Tipo, Area_ha,binomial, family)|>
  group_by(CA_ID) |>
  mutate(richness_in_Psm = n_distinct(binomial)) |>
  ungroup()

write.csv(reptiles_psm_df,paste0("Data/Lists/List of Reptiles/Reptiles_in_Psm.csv"), fileEncoding = "latin1")



#######
################
##########################

#Adding IUCN categories to programs

#Elevation from IUCN rredlist R package

get_elevation <- dget("Scripts/base/get_elevation_iucn_v1.R")


#AMPHIBIANS
PM_AMPH<- read.csv("Data/Lists/List of Amphibians/Amph_in_Pm.csv", fileEncoding = "latin1")
PM_AMPH2<-PM_AMPH%>%
  distinct(sci_name)
#Analyses amph PM

PM_AMPH_mosaics<-PM_AMPH%>%
  select(CA_ID,Nombre,Tipo,Area_ha,richness_in_Pm)%>%
  distinct(CA_ID,Nombre,Tipo,Area_ha,richness_in_Pm)

write.csv(PM_AMPH_mosaics,paste0("Data/Lists/List of Amphibians/Amphibians_summ_pm.csv"), fileEncoding = "latin1")

iucn_summary_amph_pm <- PM_AMPH %>%
  group_by(CA_ID, Nombre, category) %>%
  summarise(n = n(), .groups = "drop_last") %>%  # count per category per CA
  mutate(
    fraction = n / sum(n),
    percent  = round(fraction * 100, 1)
  ) %>%
  ungroup()

write.csv(iucn_summary_amph_pm,paste0("Data/Lists/List of Amphibians/Amphibians_IUCNsumm_pm.csv"), fileEncoding = "latin1")

PSM_AMPH<-read.csv("Data/Lists/List of Amphibians/Amph_in_Psm.csv", fileEncoding = "latin1")
PSM_AMPH2<-PSM_AMPH%>%
  distinct(sci_name)

#Analyses amph PSM

PSM_AMPH_super<-PSM_AMPH%>%
  select(CA_ID,Nombre,Tipo,Area_ha,richness_in_Psm)%>%
  distinct(CA_ID,Nombre,Tipo,Area_ha,richness_in_Psm)

write.csv(PSM_AMPH_super,paste0("Data/Lists/List of Amphibians/Amphibians_summ_psm.csv"), fileEncoding = "latin1")

iucn_summary_amph_psm <- PSM_AMPH %>%
  group_by(CA_ID, Nombre, category) %>%
  summarise(n = n(), .groups = "drop_last") %>%  # count per category per CA
  mutate(
    fraction = n / sum(n),
    percent  = round(fraction * 100, 1)
  ) %>%
  ungroup()

write.csv(iucn_summary_amph_psm,paste0("Data/Lists/List of Amphibians/Amphibians_IUCNsumm_psm.csv"), fileEncoding = "latin1")



# 
# Master_Amph<- read.csv("Docs/Report_supp/Data Tables/Amphibians/amph_in_CA_ranges_ENR_join_808.csv", fileEncoding = "latin1")
# Master_Amph2<-Master_Amph%>%
#   rename(sci_name=Scientifica.Name)



#BIRDS
PM_BIRDS<- read.csv("Data/Lists/List of Birds/Birds_in_Pm.csv", fileEncoding = "latin1")
PM_BIRDS2<-PM_BIRDS%>%
  distinct(sci_name)

Master_Birds<- read.csv("Docs/Report_supp/Data Tables/Birds/BIRD_in_CA_ranges_ENR_join2242.csv", fileEncoding = "latin1")
Master_Birds2<-Master_Birds%>%
  distinct(Scientific_name_BL,category)
Master_Birds2<-Master_Birds2%>%
  rename(sci_name=Scientific_name_BL)


PM_BIRDS3<-PM_BIRDS2%>%
  left_join(Master_Birds2,
            select(sci_name,category),
            by="sci_name")

in_PM_BIRDS3<-PM_BIRDS3%>%
  filter(!is.na(category))

Not_in_PM_BIRDS3<-PM_BIRDS3%>%
  filter(is.na(category))


# Inicializar todas las columnas nuevas primero
Not_in_PM_BIRDS3$min_elev <- NA
Not_in_PM_BIRDS3$max_elev <- NA
Not_in_PM_BIRDS3$systems <- NA
Not_in_PM_BIRDS3$population_trend <- NA

tic()
# Aplicar a todas las filas
for (i in 1:nrow(Not_in_PM_BIRDS3)) {
  
  # Separar genus y species del nombre científico
  genus <- sub(" .*", "", Not_in_PM_BIRDS3$sci_name[i])
  species <- sub(".* ", "", Not_in_PM_BIRDS3$sci_name[i])
  
  tic(paste(i,Not_in_PM_BIRDS3$sci_name[i]))
  
  if (i > 1) Sys.sleep(2)
  
  resultado <- get_elevation(genus, species)
  
  Not_in_PM_BIRDS3$min_elev[i] <- resultado$min_elev
  Not_in_PM_BIRDS3$max_elev[i] <- resultado$max_elev
  Not_in_PM_BIRDS3$systems[i] <- resultado$systems
  Not_in_PM_BIRDS3$category[i] <- resultado$category
  Not_in_PM_BIRDS3$population_trend[i] <- resultado$population_trend
  Not_in_PM_BIRDS3$restricted <- resultado$restricted
  
  toc()
}
toc()

PM_BIRDS4<-rbind(in_PM_BIRDS3,
                  select(Not_in_PM_BIRDS3,sci_name,category)
)


##### FINAL BIRDS1 ###########
PM_BIRDS5<-PM_BIRDS%>%
  left_join(PM_BIRDS4,
            select(sci_name,category),
            by="sci_name")

PM_BIRDS5 <- PM_BIRDS5 |>
  mutate(across(where(is.list), ~ sapply(., function(x) paste(x, collapse = "; "))))


write.csv(PM_BIRDS5,"Data/Lists/List of Birds/Birds_in_pm2.csv", fileEncoding = "latin1")

#Analyses birds PM

PM_BIRDS3_mosaics<-PM_BIRDS5%>%
  select(CA_ID,Nombre,Tipo,Area_ha,richness_in_Pm)%>%
  distinct(CA_ID,Nombre,Tipo,Area_ha,richness_in_Pm)

write.csv(PM_BIRDS3_mosaics,paste0("Data/Lists/List of Birds/Birds_summ_pm.csv"), fileEncoding = "latin1")

iucn_summary_birds_pm <- PM_BIRDS5 %>%
  group_by(CA_ID, Nombre, category) %>%
  summarise(n = n(), .groups = "drop_last") %>%  # count per category per CA
  mutate(
    fraction = n / sum(n),
    percent  = round(fraction * 100, 1)
  ) %>%
  ungroup()

write.csv(iucn_summary_birds_pm,paste0("Data/Lists/List of Birds/Birds_IUCNsumm_pm.csv"), fileEncoding = "latin1")

#____________
PSM_BIRDS<-read.csv("Data/Lists/List of Birds/Birds_in_Psm.csv", fileEncoding = "latin1")
PSM_BIRDS2<-PSM_BIRDS%>%
  distinct(sci_name)


PSM_BIRDS3<-PSM_BIRDS2%>%
  left_join(Master_Birds2,
            select(sci_name,category),
            by="sci_name")

in_PSM_BIRDS3<-PSM_BIRDS3%>%
  filter(!is.na(category))

Not_in_PSM_BIRDS3<-PSM_BIRDS3%>%
  filter(is.na(category))


# Inicializar todas las columnas nuevas primero
Not_in_PSM_BIRDS3$min_elev <- NA
Not_in_PSM_BIRDS3$max_elev <- NA
Not_in_PSM_BIRDS3$systems <- NA
Not_in_PSM_BIRDS3$population_trend <- NA

tic()
# Aplicar a todas las filas
for (i in 1:nrow(Not_in_PSM_BIRDS3)) {
  
  # Separar genus y species del nombre científico
  genus <- sub(" .*", "", Not_in_PSM_BIRDS3$sci_name[i])
  species <- sub(".* ", "", Not_in_PSM_BIRDS3$sci_name[i])
  
  tic(paste(i,Not_in_PSM_BIRDS3$sci_name[i]))
  
  if (i > 1) Sys.sleep(2)
  
  resultado <- get_elevation(genus, species)
  
  Not_in_PSM_BIRDS3$min_elev[i] <- resultado$min_elev
  Not_in_PSM_BIRDS3$max_elev[i] <- resultado$max_elev
  Not_in_PSM_BIRDS3$systems[i] <- resultado$systems
  Not_in_PSM_BIRDS3$category[i] <- resultado$category
  Not_in_PSM_BIRDS3$population_trend[i] <- resultado$population_trend
  Not_in_PSM_BIRDS3$restricted <- resultado$restricted
  
  toc()
}
toc()

PSM_BIRDS4<-rbind(in_PSM_BIRDS3,
                select(Not_in_PSM_BIRDS3,sci_name,category)
)

##### FINAL BIRDS2 ###########
PSM_BIRDS5<-PSM_BIRDS%>%
  left_join(PSM_BIRDS4,
            select(sci_name,category),
            by="sci_name")

PSM_BIRDS5 <- PSM_BIRDS5 |>
  mutate(across(where(is.list), ~ sapply(., function(x) paste(x, collapse = "; "))))


write.csv(PSM_BIRDS5,paste0("Data/Lists/List of Birds/Birds_in_psm2.csv"), fileEncoding = "latin1")


#Analyses birds PSM

PSM_BIRDS5_super<-PSM_BIRDS5%>%
  select(CA_ID,Nombre,Tipo,Area_ha,richness_in_Psm)%>%
  distinct(CA_ID,Nombre,Tipo,Area_ha,richness_in_Psm)

write.csv(PSM_BIRDS5_super,paste0("Data/Lists/List of Birds/Birds_summ_psm.csv"), fileEncoding = "latin1")

iucn_summary_birds_psm <- PSM_BIRDS5 %>%
  group_by(CA_ID, Nombre, category) %>%
  summarise(n = n(), .groups = "drop_last") %>%  # count per category per CA
  mutate(
    fraction = n / sum(n),
    percent  = round(fraction * 100, 1)
  ) %>%
  ungroup()

write.csv(iucn_summary_birds_psm,paste0("Data/Lists/List of Birds/Birds_IUCNsumm_psm.csv"), fileEncoding = "latin1")

#MAMMALS
PM_MAMM<- read.csv("Data/Lists/List of Mammals/Mammals_in_Pm.csv", fileEncoding = "latin1")
PM_MAMM2<-PM_MAMM%>%
  distinct(sciname)


Master_Mamm<- read.csv("Docs/Report_supp/Data Tables/Mammals/MAMMALS_in_CA_ranges_ENR_join815.csv", fileEncoding = "latin1")
Master_Mamm2<-Master_Mamm%>%
  distinct(sciname,category)

PM_MAMM3<-PM_MAMM2%>%
  left_join(Master_Mamm2,
            select(sciname,category),
            by="sciname")

In_PM_MAMM3<-PM_MAMM3%>%
  filter(!is.na(category))

Not_in_PM_MAMM3<-PM_MAMM3%>%
  filter(is.na(category))

# Inicializar todas las columnas nuevas primero
Not_in_PM_MAMM3$min_elev <- NA
Not_in_PM_MAMM3$max_elev <- NA
Not_in_PM_MAMM3$systems <- NA
Not_in_PM_MAMM3$population_trend <- NA

tic()
# Aplicar a todas las filas
for (i in 1:nrow(Not_in_PM_MAMM3)) {
  
  # Separar genus y species del nombre científico
  genus <- sub(" .*", "", Not_in_PM_MAMM3$sciname[i])
  species <- sub(".* ", "", Not_in_PM_MAMM3$sciname[i])
  
  tic(paste(i,Not_in_PM_MAMM3$sciname[i]))
  
  if (i > 1) Sys.sleep(2)
  
  resultado <- get_elevation(genus, species)
  
  Not_in_PM_MAMM3$min_elev[i] <- resultado$min_elev
  Not_in_PM_MAMM3$max_elev[i] <- resultado$max_elev
  Not_in_PM_MAMM3$systems[i] <- resultado$systems
  Not_in_PM_MAMM3$category[i] <- resultado$category
  Not_in_PM_MAMM3$population_trend[i] <- resultado$population_trend
  Not_in_PM_MAMM3$restricted <- resultado$restricted
  
  toc()
}
toc()

Not_in_PM_MAMM3$category[Not_in_PM_MAMM3$sciname == "Phyllotis occidens"] <- "NE"
Not_in_PM_MAMM3$category[Not_in_PM_MAMM3$sciname == "Arctophoca townsendi"] <- "LC"

PM_MAMM4<-rbind(In_PM_MAMM3,
                select(Not_in_PM_MAMM3,sciname,category)
                )

##### FINAL MAMMALS1 ###########
PM_MAMM5<-PM_MAMM%>%
  left_join(PM_MAMM4,
            select(sciname,category),
            by="sciname")


PM_MAMM5 <- PM_MAMM5 |>
  mutate(across(where(is.list), ~ sapply(., function(x) paste(x, collapse = "; "))))

write.csv(PM_MAMM5,paste0("Data/Lists/List of Mammals/Mammals_in_pm2.csv"), fileEncoding = "latin1")

#Analyses mammals PM

PM_MAMM5_mosaics<-PM_MAMM5%>%
  select(CA_ID,Nombre,Tipo,Area_ha,richness_in_Pm)%>%
  distinct(CA_ID,Nombre,Tipo,Area_ha,richness_in_Pm)

write.csv(PM_MAMM5_mosaics,paste0("Data/Lists/List of Mammals/Mammals_summ_pm.csv"), fileEncoding = "latin1")

iucn_summary_mammals_pm <- PM_MAMM5 %>%
  group_by(CA_ID, Nombre, category) %>%
  summarise(n = n(), .groups = "drop_last") %>%  # count per category per CA
  mutate(
    fraction = n / sum(n),
    percent  = round(fraction * 100, 1)
  ) %>%
  ungroup()

write.csv(iucn_summary_mammals_pm,paste0("Data/Lists/List of Mammals/Mammals_IUCNsumm_pm.csv"), fileEncoding = "latin1")

PM_MAMM5<-PM_MAMM5%>%
  rename(sci_name=sciname)

#_______________________

PSM_MAMMALS<-read.csv("Data/Lists/List of Mammals/Mammals_in_Psm.csv", fileEncoding = "latin1")
PSM_MAMMALS2<-PSM_MAMMALS%>%
  distinct(sciname)

PSM_MAMMALS3<-PSM_MAMMALS2%>%
  left_join(Master_Mamm2,
            select(sciname,category),
            by="sciname")

In_PSM_MAMM3<-PSM_MAMMALS3%>%
  filter(!is.na(category))

Not_in_PSM_MAMM3<-PSM_MAMMALS3%>%
  filter(is.na(category))

# Inicializar todas las columnas nuevas primero
Not_in_PSM_MAMM3$min_elev <- NA
Not_in_PSM_MAMM3$max_elev <- NA
Not_in_PSM_MAMM3$systems <- NA
Not_in_PSM_MAMM3$population_trend <- NA

tic()
# Aplicar a todas las filas
for (i in 1:nrow(Not_in_PSM_MAMM3)) {
  
  # Separar genus y species del nombre científico
  genus <- sub(" .*", "", Not_in_PSM_MAMM3$sciname[i])
  species <- sub(".* ", "", Not_in_PSM_MAMM3$sciname[i])
  
  tic(paste(i,Not_in_PSM_MAMM3$sciname[i]))
  
  if (i > 1) Sys.sleep(2)
  
  resultado <- get_elevation(genus, species)
  
  Not_in_PSM_MAMM3$min_elev[i] <- resultado$min_elev
  Not_in_PSM_MAMM3$max_elev[i] <- resultado$max_elev
  Not_in_PSM_MAMM3$systems[i] <- resultado$systems
  Not_in_PSM_MAMM3$category[i] <- resultado$category
  Not_in_PSM_MAMM3$population_trend[i] <- resultado$population_trend
  Not_in_PSM_MAMM3$restricted <- resultado$restricted
  
  toc()
}
toc()

Not_in_PSM_MAMM3$category[Not_in_PSM_MAMM3$sciname == "Saguinus fuscus"] <- "LC"
Not_in_PSM_MAMM3$category[Not_in_PSM_MAMM3$sciname == "Neoplatymops mattogrossensis"] <- "LC"
Not_in_PSM_MAMM3$category[Not_in_PSM_MAMM3$sciname == "Saguinus illigeri"] <- "NT"
Not_in_PSM_MAMM3$category[Not_in_PSM_MAMM3$sciname == "Hsunycteris dashe"] <- "NE"
Not_in_PSM_MAMM3$category[Not_in_PSM_MAMM3$sciname == "Toromys albiventris"] <- "NE"


PSM_MAMMALS4<-rbind(In_PSM_MAMM3,
                select(Not_in_PSM_MAMM3,sciname,category)
)



##### FINAL MAMMALS2 ###########
PSM_MAMMALS5<-PSM_MAMMALS%>%
  left_join(PSM_MAMMALS4,
            select(sciname,category),
            by="sciname")

PSM_MAMMALS5 <- PSM_MAMMALS5 |>
  mutate(across(where(is.list), ~ sapply(., function(x) paste(x, collapse = "; "))))

write.csv(PSM_MAMMALS5,paste0("Data/Lists/List of Mammals/Mammals_in_psm2.csv"), fileEncoding = "latin1")

#Analyses mammals PSM

PM_MAMM5_super<-PSM_MAMMALS5%>%
  select(CA_ID,Nombre,Tipo,Area_ha,richness_in_Psm)%>%
  distinct(CA_ID,Nombre,Tipo,Area_ha,richness_in_Psm)

write.csv(PM_MAMM5_super,paste0("Data/Lists/List of Mammals/Mammals_summ_psm.csv"), fileEncoding = "latin1")

iucn_summary_mammals_spm <- PSM_MAMMALS5 %>%
  group_by(CA_ID, Nombre, category) %>%
  summarise(n = n(), .groups = "drop_last") %>%  # count per category per CA
  mutate(
    fraction = n / sum(n),
    percent  = round(fraction * 100, 1)
  ) %>%
  ungroup()

write.csv(iucn_summary_mammals_spm,paste0("Data/Lists/List of Mammals/Mammals_IUCNsumm_psm.csv"), fileEncoding = "latin1")

PSM_MAMMALS5<-PSM_MAMMALS5%>%
  rename(sci_name=sciname)

#REPTILES
PM_REPT<- read.csv("Data/Lists/List of Reptiles/Reptiles_in_Pm.csv", fileEncoding = "latin1")
PM_REPT2<-PM_REPT%>%
  distinct(binomial)

Master_Reptiles<- read.csv("Docs/Report_supp/Data Tables/Reptiles/Rept_in_CA_ranges_ENR_join755.csv", fileEncoding = "latin1")
Master_Reptiles2<-Master_Reptiles%>%
  distinct(sci_name,category)

Master_Reptiles2<-Master_Reptiles2%>%
  rename(binomial=sci_name)


PM_REPT3<-PM_REPT2%>%
  left_join(Master_Reptiles2,
            select(binomial,category),
            by="binomial")

In_PM_REPT3<-PM_REPT3%>%
  filter(!is.na(category))

Not_in_REPT3<-PM_REPT3%>%
  filter(is.na(category))

# Inicializar todas las columnas nuevas primero
Not_in_REPT3$min_elev <- NA
Not_in_REPT3$max_elev <- NA
Not_in_REPT3$systems <- NA
Not_in_REPT3$population_trend <- NA

tic()
# Aplicar a todas las filas
for (i in 1:nrow(Not_in_REPT3)) {
  
  # Separar genus y species del nombre científico
  genus <- sub(" .*", "", Not_in_REPT3$binomial[i])
  species <- sub(".* ", "", Not_in_REPT3$binomial[i])
  
  tic(paste(i,Not_in_REPT3$binomial[i]))
  
  if (i > 1) Sys.sleep(2)
  
  resultado <- get_elevation(genus, species)
  
  Not_in_REPT3$min_elev[i] <- resultado$min_elev
  Not_in_REPT3$max_elev[i] <- resultado$max_elev
  Not_in_REPT3$systems[i] <- resultado$systems
  Not_in_REPT3$category[i] <- resultado$category
  Not_in_REPT3$population_trend[i] <- resultado$population_trend
  Not_in_REPT3$restricted <- resultado$restricted
  
  toc()
}
toc()

Not_in_REPT3$category[Not_in_REPT3$binomial == "Epictia septemlineata"] <- "NE"
Not_in_REPT3$category[Not_in_REPT3$binomial == "Epictia antoniogarciai"] <- "NE"
Not_in_REPT3$category[Not_in_REPT3$binomial == "Epictia vanwallachi"] <- "NE"
Not_in_REPT3$category[Not_in_REPT3$binomial == "Euspondylus excelsum"] <- "NE"
Not_in_REPT3$category[Not_in_REPT3$binomial == "Sceloporus albiventris"] <- "LC"
Not_in_REPT3$category[Not_in_REPT3$binomial == "Heterodon kennerlyi"] <- "LC"
Not_in_REPT3$category[Not_in_REPT3$binomial == "Thamnophis unilabialis"] <- "LC"
Not_in_REPT3$category[Not_in_REPT3$binomial == "Phrynosoma ornatissimum"] <- "LC"

PM_REPT4<-rbind(In_PM_REPT3,
                select(Not_in_REPT3,binomial,category)
)

##### FINAL REPTILES1 ###########
PM_REPT5<-PM_REPT%>%
  left_join(PM_REPT4,
            select(binomial,category),
            by="binomial")

PM_REPT5 <- PM_REPT5 |>
  mutate(across(where(is.list), ~ sapply(., function(x) paste(x, collapse = "; "))))

write.csv(PM_REPT5,paste0("Data/Lists/List of Reptiles/Reptiles_in_pm2.csv"), fileEncoding = "latin1")

#Analyses reptiles PM

PM_REPT5_pm<-PM_REPT5%>%
  select(CA_ID,Nombre,Tipo,Area_ha,richness_in_Pm)%>%
  distinct(CA_ID,Nombre,Tipo,Area_ha,richness_in_Pm)

write.csv(PM_REPT5_pm,paste0("Data/Lists/List of Reptiles/Reptiles_summ_pm.csv"), fileEncoding = "latin1")

iucn_summary_reptiles_pm <- PM_REPT5 %>%
  group_by(CA_ID, Nombre, category) %>%
  summarise(n = n(), .groups = "drop_last") %>%  # count per category per CA
  mutate(
    fraction = n / sum(n),
    percent  = round(fraction * 100, 1)
  ) %>%
  ungroup()

write.csv(iucn_summary_reptiles_pm,paste0("Data/Lists/List of Reptiles/Reptiles_IUCNsumm_pm.csv"), fileEncoding = "latin1")

PM_REPT5<-PM_REPT5%>%
  rename(sci_name=binomial)

#_________________
PSM_REPT<-read.csv("Data/Lists/List of Reptiles/Reptiles_in_Psm.csv", fileEncoding = "latin1")
PSM_REPT2<-PSM_REPT%>%
  distinct(binomial)

PSM_REPT3<-PSM_REPT2%>%
  left_join(Master_Reptiles2,
            select(binomial,category),
            by="binomial")

In_PSM_REPT3<-PSM_REPT3%>%
  filter(!is.na(category))

Not_in_PSM_REPT3<-PSM_REPT3%>%
  filter(is.na(category))

# Inicializar todas las columnas nuevas primero
Not_in_PSM_REPT3$min_elev <- NA
Not_in_PSM_REPT3$max_elev <- NA
Not_in_PSM_REPT3$systems <- NA
Not_in_PSM_REPT3$population_trend <- NA

tic()
# Aplicar a todas las filas
for (i in 1:nrow(Not_in_PSM_REPT3)) {
  
  # Separar genus y species del nombre científico
  genus <- sub(" .*", "", Not_in_PSM_REPT3$binomial[i])
  species <- sub(".* ", "", Not_in_PSM_REPT3$binomial[i])
  
  tic(paste(i,Not_in_PSM_REPT3$binomial[i]))
  
  if (i > 1) Sys.sleep(2)
  
  resultado <- get_elevation(genus, species)
  
  Not_in_PSM_REPT3$min_elev[i] <- resultado$min_elev
  Not_in_PSM_REPT3$max_elev[i] <- resultado$max_elev
  Not_in_PSM_REPT3$systems[i] <- resultado$systems
  Not_in_PSM_REPT3$category[i] <- resultado$category
  Not_in_PSM_REPT3$population_trend[i] <- resultado$population_trend
  Not_in_PSM_REPT3$restricted <- resultado$restricted
  
  toc()
}
toc()

Not_in_PSM_REPT3$category[Not_in_PSM_REPT3$binomial == "Morunasaurus peruvianus"] <- "LC"
Not_in_PSM_REPT3$category[Not_in_PSM_REPT3$binomial == "Anomalepis mexicanus"] <- "DD"


PSM_REPT4<-rbind(In_PSM_REPT3,
                select(Not_in_PSM_REPT3,binomial,category)
)

##### FINAL REPTILES2 ###########
PSM_REPT5<-PSM_REPT%>%
  left_join(PSM_REPT4,
            select(binomial,category),
            by="binomial")

PSM_REPT5 <- PSM_REPT5 |>
  mutate(across(where(is.list), ~ sapply(., function(x) paste(x, collapse = "; "))))

write.csv(PSM_REPT5,paste0("Data/Lists/List of Reptiles/Reptiles_in_psm2.csv"), fileEncoding = "latin1")

#Analyses reptiles PM

PM_REPT5_psm<-PSM_REPT5%>%
  select(CA_ID,Nombre,Tipo,Area_ha,richness_in_Psm)%>%
  distinct(CA_ID,Nombre,Tipo,Area_ha,richness_in_Psm)

write.csv(PM_REPT5_psm,paste0("Data/Lists/List of Reptiles/Reptiles_summ_psm.csv"), fileEncoding = "latin1")

iucn_summary_reptiles_psm <- PSM_REPT5 %>%
  group_by(CA_ID, Nombre, category) %>%
  summarise(n = n(), .groups = "drop_last") %>%  # count per category per CA
  mutate(
    fraction = n / sum(n),
    percent  = round(fraction * 100, 1)
  ) %>%
  ungroup()

write.csv(iucn_summary_reptiles_psm,paste0("Data/Lists/List of Reptiles/Reptiles_IUCNsumm_psm.csv"), fileEncoding = "latin1")


PSM_REPT5<-PSM_REPT5%>%
  rename(sci_name=binomial)

######### ALL ######################

ALL_PM<-rbind(select(PM_AMPH,CA_ID, Nombre, Tipo, Area_ha,category,sci_name,richness_in_Pm),
              select(PM_BIRDS5,CA_ID, Nombre, Tipo, Area_ha,category,sci_name,richness_in_Pm),
              select(PM_MAMM5,CA_ID, Nombre, Tipo, Area_ha,category,sci_name,richness_in_Pm),
              select(PM_REPT5,CA_ID, Nombre, Tipo, Area_ha,category,sci_name,richness_in_Pm)
              )

write.csv(ALL_PM,paste0("Data/Lists/ALL_PM.csv"), fileEncoding = "latin1")

ALL_PSM<-rbind(select(PSM_AMPH,CA_ID, Nombre, Tipo, Area_ha,category,sci_name,richness_in_Psm),
              select(PSM_BIRDS5,CA_ID, Nombre, Tipo, Area_ha,category,sci_name,richness_in_Psm),
              select(PSM_MAMMALS5,CA_ID, Nombre, Tipo, Area_ha,category,sci_name,richness_in_Psm),
              select(PSM_REPT5,CA_ID, Nombre, Tipo, Area_ha,category,sci_name,richness_in_Psm)
)

write.csv(ALL_PSM,paste0("Data/Lists/ALL_PSM.csv"), fileEncoding = "latin1")

#Analyses ALL PM

ALL_PM_pm<-ALL_PM%>%
  group_by(CA_ID) %>%
  mutate(richness_in_PA = n_distinct(sci_name)) %>%
  ungroup()%>%
  select(CA_ID,Nombre,Tipo,Area_ha,richness_in_PA)%>%
  distinct(CA_ID,Nombre,Tipo,Area_ha,richness_in_PA)

write.csv(ALL_PM_pm,paste0("Data/Lists/ALL_summ_pm.csv"), fileEncoding = "latin1")
  

iucn_summary_all_pm <- ALL_PM %>%
  group_by(CA_ID, Nombre, category) %>%
  summarise(n = n(), .groups = "drop_last") %>%  # count per category per CA
  mutate(
    fraction = n / sum(n),
    percent  = round(fraction * 100, 1)
  ) %>%
  ungroup()

write.csv(iucn_summary_all_pm,paste0("Data/Lists/ALL_IUCNsumm_pm.csv"), fileEncoding = "latin1")

#Analyses ALL PSM

ALL_PSM_psm<-ALL_PSM%>%
  group_by(CA_ID) %>%
  mutate(richness_in_Psm = n_distinct(sci_name)) %>%
  ungroup()%>%
  select(CA_ID,Nombre,Tipo,Area_ha,richness_in_Psm)%>%
  distinct(CA_ID,Nombre,Tipo,Area_ha,richness_in_Psm)

write.csv(ALL_PSM_psm,paste0("Data/Lists/ALL_summ_psm.csv"), fileEncoding = "latin1")


iucn_summary_all_psm <- ALL_PSM %>%
  group_by(CA_ID, Nombre, category) %>%
  summarise(n = n(), .groups = "drop_last") %>%  # count per category per CA
  mutate(
    fraction = n / sum(n),
    percent  = round(fraction * 100, 1)
  ) %>%
  ungroup()

write.csv(iucn_summary_all_psm,paste0("Data/Lists/ALL_IUCNsumm_psm.csv"), fileEncoding = "latin1")

