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
occ_mcepb$sensitive<- as.integer(0)

data_sens <- fread("Data/Occurrences/eBird/sensitive/occ_sensitive_21.csv")
data_sens$sensitive<- as.integer(1)

occ_mcepb2 <-rbind(occ_mcepb,
                  data_sens)

occ_mcepb_uniq <- occ_mcepb2%>%
  select('scientific_name',
         'common_name', 
         'global_unique_identifier',
         'taxon_concept_id',
         'sensitive')%>%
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
            by = c("Scientific_name_sbspp"="HBW_name"))%>%
  mutate(birdbase_source = "HBW_9.1")

spp_mcepb_concern4.1 <- spp_mcepb_concern4%>%
  filter(!is.na(IOC.15.1))

spp_mcepb_concern_mis3 <- spp_mcepb_concern4%>%
  filter(is.na(IOC.15.1))%>%
  select(all_of(oa_col))

spp_mcepb_concern5 <- spp_mcepb_concern_mis3%>%
  left_join(Birdbase%>%
              mutate(HBW_name = HBW.BirdLife.International..v9.1.), 
            by = c("Scientific_name_spp"="HBW_name"))%>%
  mutate(birdbase_source = "HBW_9.1")


spp_mcepb_concern6 <- rbind(spp_mcepb_concern2,
                            spp_mcepb_concern3,
                            spp_mcepb_concern4.1,
                            spp_mcepb_concern5)

spp_mcepb_concern6 <- spp_mcepb_concern6 %>%
  mutate(across(where(is.character), ~ na_if(.x, "")))

###########
HBW <- read.csv("Data/Lists/List of Birds/HBW-Birdlife/HBW-BL_world_checklist/Handbook of the Birds of the World and BirdLife International Digital Checklist of the Birds of the World_Version_10.csv", fileEncoding = 'latin1')

HBW_sn<- HBW%>%
  select(Scientific.name)

HBW_sn2 <- HBW_sn %>%
  mutate(
    HBW.BirdLife.International..v9.1. = sub("^([^ ]+ [^ ]+).*", "\\1", Scientific.name),
    hbw_sbspp = sub("^([^ ]+) ([^ ]+) ([^ ]+).*", "\\1 \\3", Scientific.name)
  )%>%
  select(-Scientific.name)


spp_mcepb_miss_HBW <- spp_mcepb_concern6%>%
  filter(is.na(HBW.BirdLife.International..v9.1.))%>%
  select(scientific_name,AvibaseID)


spp_mcepb_match_HBW <- spp_mcepb_miss_HBW%>%
  left_join(HBW_sn2, by=c("scientific_name"="hbw_sbspp"))%>%
  mutate(other_source = "HBW_10_sbspp")

spp_mcepb_match_HBW2 <- spp_mcepb_match_HBW%>%filter(!is.na(HBW.BirdLife.International..v9.1.))

spp_mcepb_miss_HBW2 <- spp_mcepb_match_HBW%>%filter(is.na(HBW.BirdLife.International..v9.1.))

source("Scripts/Git/NCI_biodiversity_tool/base/birds/avibaseid.R")

ab_id<- str_extract(spp_mcepb_miss_HBW2$AvibaseID, "(?<=avibase-)[A-F0-9]+")
  
species_parent <- sapply(ab_id, get_parent_species)

sp<- data.frame(scientific_name= spp_mcepb_miss_HBW2$scientific_name,
                AvibaseID = spp_mcepb_miss_HBW2$AvibaseID, 
                HBW.BirdLife.International..v9.1.=species_parent,
                other_source = "avibase")

rownames(sp) <- NULL


spp_mcepb_match_HBW3 <- rbind(spp_mcepb_match_HBW2,
                              sp)

#spp_mcepb_match_HBW3[spp_mcepb_match_HBW3$scientific_name == "Scytalopus whitneyi", 'HBW.BirdLife.International..v9.1.'] <- "New species1"
#spp_mcepb_match_HBW3[spp_mcepb_match_HBW3$scientific_name == "Scytalopus frankeae", 'HBW.BirdLife.International..v9.1.'] <- "New species2"


occ_avi_birdbase_hbw <- spp_mcepb_concern6 %>%
  left_join(spp_mcepb_match_HBW3, by = "scientific_name", suffix = c("", "_new")) %>%
  mutate(HBW.BirdLife.International..v9.1. = coalesce(HBW.BirdLife.International..v9.1., HBW.BirdLife.International..v9.1._new)) %>%
  select(-HBW.BirdLife.International..v9.1._new, -AvibaseID_new)

occ_avi_birdbase_hbw <- occ_avi_birdbase_hbw %>%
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

occ_avi_birdbase_hbw <- occ_avi_birdbase_hbw %>%
  mutate(
    Species_code_Cornell_Lab = if_else(
      Scientific_name %in% names(manual_codes),
      manual_codes[Scientific_name],
      Species_code_Cornell_Lab
    )
  )

occ_avi_birdbase_hbw <- occ_avi_birdbase_hbw %>%
  mutate(
    eBird_URL = if_else(
      !is.na(Species_code_Cornell_Lab) & Species_code_Cornell_Lab != "",
      paste0("https://ebird.org/species/", Species_code_Cornell_Lab),
      NA_character_
    )
  ) %>%
  relocate(eBird_URL, .after = Species_code_Cornell_Lab)

occ_avi_birdbase_hbw2<- occ_avi_birdbase_hbw%>%
  rename(sci_name=HBW.BirdLife.International..v9.1.)

#Data from IUCN rredlist R package

source("Scripts/Git/NCI_biodiversity_tool/base/functions_iucn.R")

col2<-names(occ_avi_birdbase_hbw2)

library(dplyr)

lookup <- c(
  "Nesotriccus maranonicus" = "Phaeomyias tumbezana",
  "Scytalopus whitneyi" = "Scytalopus schulenbergi",
  "Scytalopus frankeae" = "Scytalopus altirostris",
  "Grallaria gravesi" = "Grallaria rufula",
  "Grallaria oneilli" = "Grallaria rufula",
  "Grallaria sinaensis" = "Grallaria rufula",
  "Astur atricapillus" = "Accipiter gentilis"
)

occ_avi_birdbase_hbw3 <- occ_avi_birdbase_hbw2 %>%
  mutate(
    sci_name = ifelse(
      scientific_name %in% names(lookup),
      lookup[scientific_name],
      sci_name
    )
  )

occ_avi_birdbase_hbw3 <- occ_avi_birdbase_hbw3 %>%
  mutate(split = ifelse(scientific_name == sci_name, "N", "Y"))

wch_n<-occ_avi_birdbase_hbw3%>%
  filter(split=='N')%>%
  distinct(sci_name)

wch_y<-occ_avi_birdbase_hbw3%>%
  filter(split=='Y')%>%
  distinct(sci_name)

occ_avi_birdbase_hbw3_uni<-occ_avi_birdbase_hbw3%>%
  distinct(sci_name)


results_df  <- run_iucn_batch(occ_avi_birdbase_hbw3)


#############


results_df <- results_df |>
  mutate(across(where(is.list), ~ sapply(., function(x) paste(x, collapse = "; "))))

write.csv(results_df,"Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_Master.csv")


#Comparing with range data

results_df<- fread("Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_Master.csv")
occ_mcepb<- fread("Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445.csv")

occ_mcepb_sel <- occ_mcepb2%>%
  select(scientific_name, checklist_id,iba_code,sampling_event_identifier,protocol_name,
         duration_minutes,effort_distance_km, all_species_reported,latitude, longitude, sensitive
         )%>%
  distinct(scientific_name, latitude, longitude, .keep_all = TRUE)


occ_mcepb_full <- occ_mcepb_sel%>%
  left_join(results_df, by='scientific_name')

fwrite(occ_mcepb_full,"Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_Master_full.csv", bom = TRUE)

results_df_mis<-results_df%>%
  filter(is.na(results_df$X2024.IUCN.Red.List.category))

results_df_sname<-results_df%>%
  distinct(scientific_name)%>%
  left_join(Avilist_sel%>%
              distinct(Scientific_name_sbspp, .keep_all = TRUE),
            by=c('scientific_name'='Scientific_name_spp'))


eBird_df <- fread("Data/Lists/List of Birds/eBird/eBird-Clements_v2025-integrated-checklist-October-2025.csv")
eBird_df2<-eBird_df%>%
  rename("eBird_scientific_name"="scientific name")%>%
  mutate(
    Scientific_name_spp = sub("^([^ ]+ [^ ]+).*", "\\1", eBird_scientific_name),
    Scientific_name_sbspp = sub("^([^ ]+) ([^ ]+) ([^ ]+).*", "\\1 \\3", eBird_scientific_name)
  )

ranges_3473<- fread("Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/master_bird_ranges_3473.csv")

ranges_3473_df_Uniq <-ranges_3473%>%
  select('sci_name','common_name')%>%
  distinct(sci_name, .keep_all = TRUE)%>%
  left_join(Avilist_sel%>%
              select(Scientific_name ,Scientific_name_spp,Scientific_name_sbspp)%>%
              distinct(Scientific_name_sbspp, .keep_all = TRUE),
            by= c('sci_name'='Scientific_name_sbspp'))














ranges_3473_df_Uniq <-ranges_3473%>%
  select('sci_name','common_name')%>%
  distinct(sci_name, .keep_all = TRUE)%>%
  left_join(eBird_df2%>%
              select(Scientific_name_spp,Scientific_name_sbspp)%>%
              distinct(Scientific_name_sbspp, .keep_all = TRUE),
            by= c('sci_name'='Scientific_name_sbspp'))
  
ranges_3473_df_Uniq <- ranges_3473_df_Uniq %>%
  mutate(
    sci_name2 = case_when(
      str_detect(Scientific_name_spp, "/") ~ sci_name,
      TRUE ~ coalesce(Scientific_name_spp, sci_name)
    )
  )

ranges_3473_df_Uniq2 <- ranges_3473_df_Uniq %>%
  left_join(Avilist_sel%>%
              select(Scientific_name_spp,Scientific_name_sbspp,English_name_AviList)%>%
              distinct(Scientific_name_sbspp, .keep_all = TRUE)%>%
              mutate(sn_sbspp = Scientific_name_sbspp),
            by= c('Scientific_name_spp'='sn_sbspp'))
  
ranges_3473_df_Uniq2 <- ranges_3473_df_Uniq2 %>%
  mutate(
    sci_name3 = coalesce(Scientific_name_spp.y, sci_name)
  )


dif1<- data.frame(scientific_name=setdiff(results_df$sci_name,ranges_3473_df_Uniq$Scientific_name_spp)) #Occ not in ranges
dif1.1<- data.frame(scientific_name=setdiff(results_df$sci_name,ranges_3473_df_Uniq$sci_name)) #Occ not in ranges


dif2<- data.frame(sci_name=setdiff(ranges_3473_df_Uniq$sci_name2,results_df$sci_name)) #
dif2.2<- data.frame(sci_name=setdiff(ranges_3473_df_Uniq$sci_name,results_df$sci_name)) 

Avilist_sel_un <- Avilist_sel%>%
  distinct(Scientific_name_sbspp, .keep_all = TRUE)

dif2_sbspp <- dif2%>%
  left_join(Avilist_sel_un, by= c('scientific_name'='Scientific_name_sbspp'))%>%
  select(scientific_name,Scientific_name_spp)

dif2_sbspp <- dif2_sbspp %>%
  mutate(split = ifelse(scientific_name == Scientific_name_spp, "N", "Y"))


wch_n2<-dif2_sbspp%>%
  filter(split=='N')%>%
  distinct(scientific_name)

wch_y2<-dif2_sbspp%>%
  filter(split=='Y')%>%
  distinct(scientific_name)





dif3<- data.frame(scientific_name=setdiff(ranges_3473_df_Uniq$scientific_name,occ_avi_birdbase_hbw3_uni$sci_name)) 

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

