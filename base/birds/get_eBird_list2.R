#-------------------------
# LOAD PACKAGES
#-------------------------
library(auk)
library(dplyr)
library(terra)
library(stringr)
library(data.table)
library(janitor)
library(tictoc)
library(data.table)



#-------------------------
# SET WORKING DIRECTORY
#-------------------------
setwd("D:/Projects2026/NCI_2026/")

#-------------------------
# READ FILTERED DATA INTO R
#-------------------------
ebd_data_col <- read_ebd("Data/Occurrences/eBird/countries/ebd_CO_relJan-2026/ebd_CO_relJan-2026.txt")
ebd_data_col_a <-ebd_data_col%>%filter(approved==1) %>%  
  filter(!str_detect(scientific_name, regex("undescribed", ignore_case = TRUE))) %>%
  distinct(latitude, longitude, scientific_name, .keep_all = TRUE)
ebd_data_ecu <- read_ebd("Data/Occurrences/eBird/countries/ebd_EC_relJan-2026/ebd_EC_relJan-2026.txt")
ebd_data_ecu_a <-ebd_data_ecu%>%filter(approved==1) %>%  
  filter(!str_detect(scientific_name, regex("undescribed", ignore_case = TRUE)))%>%
  distinct(latitude, longitude, scientific_name,.keep_all = TRUE)
ebd_data_per <- read_ebd("Data/Occurrences/eBird/countries/ebd_PE_relJan-2026/ebd_PE_relJan-2026.txt")
ebd_data_per_a <-ebd_data_per%>%filter(approved==1) %>%  
  filter(!str_detect(scientific_name, regex("undescribed", ignore_case = TRUE)))%>%
  distinct(latitude, longitude, scientific_name,.keep_all = TRUE)
ebd_data_bol <- read_ebd("Data/Occurrences/eBird/countries/ebd_BO_relJan-2026/ebd_BO_relJan-2026.txt")
ebd_data_bol_a <-ebd_data_bol%>%filter(approved==1) %>%  
  filter(!str_detect(scientific_name, regex("undescribed", ignore_case = TRUE)))%>%
  distinct(latitude, longitude, scientific_name,.keep_all = TRUE)
ebd_data_mex <- read_ebd("Data/Occurrences/eBird/countries/ebd_MX_relJan-2026/ebd_MX_relJan-2026.txt")
ebd_data_mex_a <-ebd_data_mex%>%filter(approved==1) %>%  
  filter(!str_detect(scientific_name, regex("undescribed", ignore_case = TRUE)))%>%
  distinct(latitude, longitude, scientific_name,.keep_all = TRUE)

# ===============================

# 2. Species list from eBird website
# ===============================

species_1 <- read.csv("Data/Lists/List of Birds/eBird/eBird_Col_1955.csv", stringsAsFactors = FALSE)
species_2 <- read.csv("Data/Lists/List of Birds/eBird/eBird_Ecu_1708.csv", stringsAsFactors = FALSE)
species_3 <- read.csv("Data/Lists/List of Birds/eBird/eBird_Per_1892.csv", stringsAsFactors = FALSE)
species_4 <- read.csv("Data/Lists/List of Birds/eBird/eBird_Bol_1432.csv", stringsAsFactors = FALSE)
species_5 <- read.csv("Data/Lists/List of Birds/eBird/eBird_Mex_1135.csv", stringsAsFactors = FALSE)


# ===============================
# 3. Get occurrences from lists
# ===============================


spp_col <- species_1%>%
  left_join(ebd_data_col_a, by="scientific_name")

spp_col_mis <- spp_col%>%filter(is.na(category))%>%distinct(scientific_name)

spp_ecu <- species_2%>%
  left_join(ebd_data_ecu_a, by="scientific_name")

spp_ecu_mis <- spp_ecu%>%filter(is.na(category))%>%distinct(scientific_name)

spp_per <- species_3%>%
  left_join(ebd_data_per_a, by="scientific_name")

spp_per_mis <- spp_per%>%filter(is.na(category))%>%distinct(scientific_name)

spp_bol <- species_4%>%
  left_join(ebd_data_bol_a, by="scientific_name")

spp_bol_mis <- spp_bol%>%filter(is.na(category))%>%distinct(scientific_name)

spp_mex <- species_5%>%
  left_join(ebd_data_mex_a, by="scientific_name")

spp_mex_mis <- spp_mex%>%filter(is.na(category))%>%distinct(scientific_name)



spp_mcepb2 <- rbind(spp_col,
                       spp_ecu,
                       spp_per,
                       spp_bol,
                       spp_mex)

spp_mcepb_unique <- spp_mcepb2%>%
  distinct(scientific_name, .keep_all = TRUE)

fwrite(
  spp_mcepb2,
  "Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445.csv",
  bom = TRUE
)
#write.csv(spp_mcepb2,"Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445.csv", fileEncoding = "latin1")

#__________________________________________________________________________

# Spatial Intersection by AOI

#__________________________________________________________________________

#Transform to spatial
spp_col_vect <- vect(spp_col, geom = c("longitude", "latitude"),
                 crs  = "EPSG:4326")

spp_ecu_vect <- vect(spp_ecu, geom = c("longitude", "latitude"),
                     crs  = "EPSG:4326")

spp_per_vect <- vect(spp_per, geom = c("longitude", "latitude"),
                     crs  = "EPSG:4326")

spp_bol_vect <- vect(spp_bol, geom = c("longitude", "latitude"),
                     crs  = "EPSG:4326")

spp_mex_vect <- vect(spp_mex, geom = c("longitude", "latitude"),
                     crs  = "EPSG:4326")


#Area of interest
AOI1 <- vect("Data/CountryBoundaries/MCEPB.gpkg")
AOI2 <- vect("Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp")
AOI3 <- vect("Data/Protected_Areas/Programas/Mosaicos/Mosaicos.shp")
AOI4 <- vect("Data/Protected_Areas/Programas/Supermosaicos/Supermosaicos.shp")

#Intersect poinst with area of interest
ebd_aoi  <- spp_per_vect[AOI4]
ebd_aoi_df <- as.data.frame(ebd_aoi, geom = "XY") 

write.csv(ebd_aoi_df,"Data/Occurrences/eBird/eBird_AOI/Supermosaic_PER_1261.csv")


#__________________________________________________________________________

# Reading intersected occurrences with AOI

#__________________________________________________________________________

ebd_aoi_col<- read.csv("Data/Occurrences/eBird/eBird_AOI/NCI_COL_1103.csv", fileEncoding = "latin1")
ebd_aoi_ecu<- read.csv("Data/Occurrences/eBird/eBird_AOI/NCI_ECU_1445.csv", fileEncoding = "latin1")
ebd_aoi_per<- read.csv("Data/Occurrences/eBird/eBird_AOI/NCI_PER_1349.csv", fileEncoding = "latin1")
ebd_aoi_bol<- read.csv("Data/Occurrences/eBird/eBird_AOI/NCI_BOL_396.csv", fileEncoding = "latin1")
ebd_aoi_mex<- read.csv("Data/Occurrences/eBird/eBird_AOI/NCI_MEX_316.csv", fileEncoding = "latin1")


ebd_aoi_mcepb <- rbind(ebd_aoi_col,
                       ebd_aoi_ecu,
                       ebd_aoi_per,
                       ebd_aoi_bol,
                       ebd_aoi_mex)

ebd_aoi_mcepb_uniq <- ebd_aoi_mcepb %>%
  distinct(scientific_name)

length(unique(ebd_aoi_mcepb$scientific_name))

#Mosaics
ebd_aoi_ecu<- read.csv("Data/Occurrences/eBird/eBird_AOI/Mosaic_ECU_1276.csv", fileEncoding = "latin1")
ebd_aoi_per<- read.csv("Data/Occurrences/eBird/eBird_AOI/Mosaic_PER_1374.csv", fileEncoding = "latin1")
ebd_aoi_mex<- read.csv("Data/Occurrences/eBird/eBird_AOI/Mosaic_MEX_458.csv", fileEncoding = "latin1")

ebd_aoi_epm <- rbind(ebd_aoi_ecu,
                     ebd_aoi_per,
                     ebd_aoi_mex
)

ebd_aoi_epm_uniq <- ebd_aoi_epm %>%
  distinct(scientific_name)

length(unique(ebd_aoi_epm$scientific_name))

#Supermosaics
ebd_aoi_col<- read.csv("Data/Occurrences/eBird/eBird_AOI/Supermosaic_COL_151.csv", fileEncoding = "latin1")
ebd_aoi_ecu<- read.csv("Data/Occurrences/eBird/eBird_AOI/Supermosaic_ECU_1332.csv", fileEncoding = "latin1")
ebd_aoi_per<- read.csv("Data/Occurrences/eBird/eBird_AOI/Supermosaic_PER_1261.csv", fileEncoding = "latin1")

ebd_aoi_cep <- rbind(ebd_aoi_col,
                     ebd_aoi_ecu,
                     ebd_aoi_per
)

ebd_aoi_cep_uniq <- ebd_aoi_cep %>%
  distinct(scientific_name)


length(unique(ebd_aoi_cep$scientific_name))


#__________________________________________________________________________

# Compute richness per AOI

#__________________________________________________________________________

#Transform to spatial
ebd_aoi_epm_vect <- vect(ebd_aoi_epm, geom = c("x", "y"),
                         crs  = "EPSG:4326")


# Load R function that computes species–PA relationships
path_function <- "Scripts/Git/NCI_biodiversity_tool/base/complete_scripts/"
ranges_pa <- dget(file.path(path_function, "Ranges_in_PA_fun.R"))

spp_name<- ebd_aoi_epm_vect$scientific_name

# Running function
r_pa <- ranges_pa(ebd_aoi_epm_vect, spp_name, AOI3)

# Extract outputs
n_spp     <- r_pa[[1]]                                                              # Total species richness across all CAs
spp_in_aoi <- r_pa[[2]]                                                             # Species-by-CA table with richness
ranges_in_aoi <- r_pa[[3]]                                                          # points overlapping AOI  

write.csv(spp_in_aoi, "Data/Occurrences/eBird/eBird_AOI/Mosaic_MEP_1884.csv", fileEncoding = "latin1")
writeVector(ranges_in_aoi, "Data/Occurrences/eBird/eBird_AOI/Mosaic_MEP_1884.gpkg",overwrite = TRUE)


#__________________________________________________________________________

# HARMONIZATION OF OCCURRENCES

#__________________________________________________________________________
Avilist <- read.csv('Data/Lists/List of Birds/AviList-v2025-11Jun-extended.csv', fileEncoding = 'latin1')
Avilist_sel <- Avilist %>%
  mutate(
    Scientific_name_spp = sub("^([^ ]+ [^ ]+).*", "\\1", Scientific_name),
    Scientific_name_sbspp = sub("^([^ ]+) ([^ ]+) ([^ ]+).*", "\\1 \\3", Scientific_name)
  ) %>%
  select(
    Family,
    Family_English_name,
    Scientific_name,
    English_name_BirdLife_v9,
    English_name_AviList,
    Scientific_name_spp,
    Scientific_name_sbspp,
    Species_code_Cornell_Lab,
    BirdLife_DataZone_URL,
    Birds_of_the_World_URL,
    AvibaseID
  )

occ_mcepb <- fread("Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445.csv")
occ_mcepb_uniq <- occ_mcepb%>%
  select('scientific_name',
         'common_name', 
         'global_unique_identifier',
         'taxon_concept_id')%>%
  distinct(scientific_name, .keep_all = TRUE)

  
occ_avi <- occ_mcepb_uniq %>%
  left_join(
    Avilist_sel %>%
      mutate(sn = Scientific_name),
    by = c("scientific_name" = "sn")
  ) %>%
  mutate(avilist_source = "species")

occ_avi_match1 <- occ_avi%>%filter(!is.na(Family))

occ_avi_unmatch1 <- occ_mcepb_uniq%>%
  anti_join(Avilist_sel,
            by = c("scientific_name"="Scientific_name"))

occ_avi2 <- occ_avi_unmatch1%>%
  left_join(Avilist_sel%>%
              mutate(sbspp = Scientific_name_sbspp),
            by = c("scientific_name"="sbspp")) %>%
  mutate(avilist_source = "subspecies")

occ_avi_match2 <- occ_avi2%>%filter(!is.na(Family))

occ_avi_unmatch2 <- occ_avi_unmatch1%>%
  anti_join(Avilist_sel,
            by = c("scientific_name"="Scientific_name_sbspp"))

occ_avi_match3 <- occ_avi_unmatch2%>%
  left_join(Avilist_sel%>%
              mutate(ena = English_name_AviList),
            by = c("common_name"="ena"))%>%
  mutate(avilist_source = "common_name")

occ_avi3 <- rbind(occ_avi_match1,
                  occ_avi_match2,
                  occ_avi_match3)

#########
Birdbase <- read.csv("Data/Lists/List of Birds/BIRDBASE_v2025.csv", fileEncoding = 'latin1')
oa_col <- names(occ_avi3)

spp_mcepb_concern<- occ_avi3%>%
  left_join(Birdbase%>%
              mutate(Avilist = AviList.v1.2025), 
            by = c("scientific_name"="Avilist")) %>%
mutate(birdbase_source = "avilist_2025")
  

spp_mcepb_concern2 <- spp_mcepb_concern%>%
  filter(!is.na(IOC.15.1))

spp_mcepb_concern_mis <- spp_mcepb_concern%>%
  filter(is.na(IOC.15.1))%>%
  select(all_of(oa_col))

spp_mcepb_concern_match <- spp_mcepb_concern_mis%>%
  left_join(Birdbase%>%
              mutate(eBird_name = eBird.Clements..V2024b.), 
            by = c("scientific_name"="eBird_name"))%>%
  mutate(birdbase_source = "eBird_2024")

spp_mcepb_concern3 <- spp_mcepb_concern_match%>%filter(!is.na(IOC.15.1))

spp_mcepb_concern_mis2 <- spp_mcepb_concern_match%>%
  filter(is.na(IOC.15.1))%>%
  select(all_of(oa_col))


spp_mcepb_concern4 <- spp_mcepb_concern_mis2%>%
  left_join(Birdbase%>%
              mutate(HBW_name = HBW.BirdLife.International..v9.1.), 
            by = c("Scientific_name_spp"="HBW_name"))%>%
  mutate(birdbase_source = "HBW_9.1")


spp_mcepb_concern5 <- rbind(spp_mcepb_concern2,
                            spp_mcepb_concern3,
                            spp_mcepb_concern4)

spp_mcepb_concern5 <- spp_mcepb_concern5 %>%
  mutate(across(where(is.character), ~ na_if(.x, "")))

###########
HBW <- read.csv("Data/Lists/List of Birds/HBW-Birdlife/HBW-BL_world_checklist/Handbook of the Birds of the World and BirdLife International Digital Checklist of the Birds of the World_Version_10.csv", fileEncoding = 'latin1')

HBW_sn<- HBW%>%
  select(Scientific.name)

HBW_sn2 <- HBW_sn %>%
  mutate(
    HBW.BirdLife.International..v9.1. = sub("^([^ ]+ [^ ]+).*", "\\1", Scientific.name),
    hbw_sbspp = sub("^([^ ]+) ([^ ]+) ([^ ]+).*", "\\1 \\3", Scientific.name)
  )


spp_mcepb_miss_HBW <- spp_mcepb_concern5%>%
  filter(is.na(HBW.BirdLife.International..v9.1.))%>%
  select(scientific_name,AvibaseID)


spp_mcepb_match_HBW <- spp_mcepb_miss_HBW%>%
  left_join(HBW_sn2, by=c("scientific_name"="hbw_sbspp"))%>%
  mutate(other_source = "HBW_10_sbspp")

spp_mcepb_miss_HBW2 <- spp_mcepb_match_HBW%>%filter(is.na(hbw_spp))

source("Scripts/Git/NCI_biodiversity_tool/base/birds/avibaseid.R")

ab_id<- str_extract(spp_mcepb_miss_HBW2$AvibaseID, "(?<=avibase-)[A-F0-9]+")
  
species_parent <- sapply(ab_id, get_parent_species)

sp<- data.frame(AvibaseID = spp_mcepb_miss_HBW2$AvibaseID, 
                hbw_spp=species_parent,
                other_source = "avibase")

rownames(sp) <- NULL


spp_mcepb_match_HBW2<- spp_mcepb_match_HBW%>%
  left_join(sp, by='AvibaseID')







info_df<-spp_mcepb_concern5%>%
  rename(sci_name=HBW.BirdLife.International..v9.1.)










#Elevation from IUCN rredlist R package

source("Scripts/Git/NCI_biodiversity_tool/base/functions_iucn.R")



results_df   <- run_iucn_batch(info_df)


#Which species are missing???
spp_not_BL <- results_df %>%
  filter(is.na(sci_name)) %>%
  select(scientific_name)

spp_not_BL2<-spp_not_BL%>%
  left_join(ol_ec, by= c('scientific_name'='Scientific.Name.AviList'))



#############

#With Avilist
source("Scripts/Git/NCI_biodiversity_tool/base/birds/harmonize.R")






results_df2 <- harmonize_taxonomy(results_df, Avilist_sel)


results_df3<- results_df2%>%
  left_join(spp_mcepb_concern5, by='scientific_name')

results_df3 <- results_df3 %>%
  mutate(Family = coalesce(Family.AviList.v1.2025, Family.HBW.BirdLife.v9.1..2024.,Family.Clements.v2024b,Family.IOC.15.1))

results_df3[results_df3$scientific_name == "Formicarius destructus", 'Family'] <- "Formicariidae"
results_df3[results_df3$scientific_name == "Myiarchus flavidior", 'Family'] <-"Tyrannidae"
results_df3[results_df3$scientific_name == "Euthlypis lachrymosa", 'Family'] <-"Parulidae"
results_df3[results_df3$scientific_name == "Vireo swainsoni", 'Family'] <-"Vireonidae"


results_df3 <- results_df3 %>%
  mutate(iucn = coalesce(category, X2024.IUCN.Red.List.category))

results_df3$iucn[is.na(results_df3$iucn)] <- "NE"

results_df3 <- results_df3 %>%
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
  "Tyto furcata"               = "brnowl",
  "Setophaga petechia"         = "manwar1",
  "Asthenes huancavelicae"     = "patcan1"
)

results_df3 <- results_df3 %>%
  mutate(
    Species_code_Cornell_Lab = if_else(
      Scientific_name %in% names(manual_codes),
      manual_codes[Scientific_name],
      Species_code_Cornell_Lab
    )
  )

results_df3 <- results_df3 %>%
  mutate(
    eBird_URL = if_else(
      !is.na(Species_code_Cornell_Lab) & Species_code_Cornell_Lab != "",
      paste0("https://ebird.org/species/", Species_code_Cornell_Lab),
      NA_character_
    )
  ) %>%
  relocate(eBird_URL, .after = Species_code_Cornell_Lab)


results_df3 <- results_df3 |>
  mutate(across(where(is.list), ~ sapply(., function(x) paste(x, collapse = "; "))))

write.csv(results_df3,"Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_Master.csv")

#AOI species of concern

AOI_concern <- ebd_aoi_mcepb_uniq%>%
  left_join(info_df, by="scientific_name")

info_df$Family.HBW.BirdLife.v9.1..2024.[info_df$Family.HBW.BirdLife.v9.1..2024. == ""] <- NA
info_df$Family.AviList.v1.2025[info_df$Family.AviList.v1.2025 == ""] <- NA


#Comparing with range data

ranges_3473<- fread("Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/master_bird_ranges_3473.csv")
ranges_3473_df_Uniq <-ranges_3473%>%
  select('sci_name','scientific_name')%>%
  distinct(sci_name, .keep_all = TRUE)
  
dup<-ranges_3473_df_Uniq[duplicated(ranges_3473_df_Uniq$scientific_name),]

dif1<- data.frame(scientific_name=setdiff(results_df3$sci_name,ranges_3473_df_Uniq$sci_name)) #Occ not in ranges
dif2<- data.frame(scientific_name=setdiff(ranges_3473_df$sci_name,results_df3$sci_name)) #


dif2_sub <-dif2%>%
  left_join(ranges_3473_df_Uniq, by=c('scientific_name'='sci_name'))


subspecies <- dif2_sub %>%
  filter(str_count(scientific_name.y , " ") >= 2)

species <- dif2_sub %>%
  filter(str_count(scientific_name.y , " ") < 2)


ranges_aoi <- read.csv("Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/BOTW_ENM_CA_2466.csv")
ranges_df <-  data.frame(sci_name=unique(ranges_aoi$sci_name))


HBW_Avilist<- read.csv("Data/Lists/List of Birds/HBW_AVILIST_MCEPB_3473.csv")

BOTW_ENM_joined <- ranges_3473 %>% left_join(HBW_Avilist, by = "sci_name") 

dif1<- data.frame(scientific_name=setdiff(ranges_df$sci_name,AOI_concern$HBW.BirdLife.International..v9.1.))

