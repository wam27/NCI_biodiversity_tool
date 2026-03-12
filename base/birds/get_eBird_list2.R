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
# 2. Species list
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



spp_mcepb <- rbind(spp_col,
                       spp_ecu,
                       spp_per,
                       spp_bol,
                       spp_mex)

spp_mcepb_unique <- spp_mcepb%>%
  distinct(scientific_name, .keep_all = TRUE)


write.csv(spp_mcepb,"Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445.csv")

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

# HARMONIZATION

#__________________________________________________________________________


#Species of concern

Avilist <- read.csv('Data/Lists/List of Birds/AviList-v2025-11Jun-extended.csv', fileEncoding = 'latin1')
Avilist$Subspecies <- sub( "^([^ ]+) [^ ]+ ([^ ]+).*$", "\\1 \\2", Avilist$Scientific_name) #Get subspecies as species

Birdbase <- read.csv("Data/Lists/List of Birds/BIRDBASE_v2025.csv", fileEncoding = 'latin1')


spp_mcepb_concern<- spp_mcepb_unique%>%
  select("scientific_name")%>%
  left_join(Birdbase%>%
              mutate(Avilist = AviList.v1.2025), 
            by = c("scientific_name"="Avilist"))#%>%
  #distinct(Subspecies, .keep_all = TRUE)
  

spp_mcepb_concern2 <- spp_mcepb_concern%>%filter(!is.na(IOC.15.1))


spp_mcepb_concern_mis <- spp_mcepb_concern%>%filter(is.na(IOC.15.1))%>%
  select("scientific_name")%>%
  left_join(Birdbase%>%
              mutate(eBird_name = eBird.Clements..V2024b.), 
            by = c("scientific_name"="eBird_name"))

spp_mcepb_concern3 <- spp_mcepb_concern_mis%>%filter(!is.na(IOC.15.1))


spp_mcepb_concern_mis2 <- spp_mcepb_concern_mis%>%filter(is.na(IOC.15.1))%>%
  select("scientific_name")%>%
  left_join(Birdbase%>%
              mutate(HBW_name = HBW.BirdLife.International..v9.1.), 
            by = c("scientific_name"="HBW_name"))



spp_mcepb_concern5 <- rbind(spp_mcepb_concern2,
                            spp_mcepb_concern3,
                            spp_mcepb_concern_mis2)

spp_mcepb_concern5[spp_mcepb_concern5$scientific_name == "Euthlypis lachrymosa", "X2024.IUCN.Red.List.category"] <- "LC"

spp_mcepb_concern5 <- spp_mcepb_concern5 %>%
  mutate(
    X2024.IUCN.Red.List.category =
      if_else(
        is.na(X2024.IUCN.Red.List.category) |
          trimws(X2024.IUCN.Red.List.category) == "",
        "NE",
        X2024.IUCN.Red.List.category
      )
  )


IUCN_table_all <- data.frame(category=spp_mcepb_concern5$X2024.IUCN.Red.List.category)

sum(sum(IUCN_table_all$category=="CR"),
    sum(IUCN_table_all$category=="EN"),
    sum(IUCN_table_all$category=="VU"))


info_df<-spp_mcepb_concern5

#Elevation from IUCN rredlist R package

get_elevation <- dget("Scripts/Git/NCI_biodiversity_tool/base/get_elevation_iucn_v1.R")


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
  genus <- sub(" .*", "", info_df$HBW.BirdLife.International..v9.1.[i])
  species <- sub(".* ", "", info_df$HBW.BirdLife.International..v9.1.[i])
  
  tic(paste(i,info_df$HBW.BirdLife.International..v9.1.[i]))
  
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




IUCN_table_all2 <- data.frame(category=info_df$category)

sum(sum(IUCN_table_all2$category=="CR", na.rm = TRUE),
    sum(IUCN_table_all2$category=="EN", na.rm = TRUE),
    sum(IUCN_table_all2$category=="VU", na.rm = TRUE))

endemic <- sum(info_df$endemic==TRUE, na.rm = TRUE)


info_df$Family.HBW.BirdLife.v9.1..2024.[info_df$Family.HBW.BirdLife.v9.1..2024. == ""] <- NA
info_df$Family.AviList.v1.2025[info_df$Family.AviList.v1.2025 == ""] <- NA

info_df <- info_df %>%
  mutate(Family = coalesce(Family.AviList.v1.2025, Family.HBW.BirdLife.v9.1..2024.,Family.Clements.v2024b))

info_df[info_df$scientific_name == "Formicarius destructus", 'Family'] <- "Formicariidae"
info_df[info_df$scientific_name == "Myiarchus flavidior", 'Family'] <-"Tyrannidae"
info_df[info_df$scientific_name == "Euthlypis lachrymosa", 'Family'] <-"Parulidae"
info_df[info_df$scientific_name == "Vireo swainsoni", 'Family'] <-"Vireonidae"

info_df <- info_df |>
  mutate(across(where(is.list), ~ sapply(., function(x) paste(x, collapse = "; "))))

write.csv(info_df,"Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_Master.csv")

#AOI species of concern

AOI_concern <- ebd_aoi_mcepb_uniq%>%
  left_join(info_df, by="scientific_name")


IUCN_table_AOI <- data.frame(category=AOI_concern$category)

sum(sum(IUCN_table_AOI$category=="CR", na.rm = TRUE),
    sum(IUCN_table_AOI$category=="EN", na.rm = TRUE),
    sum(IUCN_table_AOI$category=="VU", na.rm = TRUE))

endemic_AOI <- sum(AOI_concern$endemic==TRUE, na.rm = TRUE)


#Comparing with range data

ranges_3473<- vect("Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/BOTW_MCEPB_3473.gpkg")


ranges_aoi <- read.csv("Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/BOTW_ENM_CA_2466.csv")
ranges_df <-  data.frame(sci_name=unique(ranges_aoi$sci_name))


HBW_Avilist<- read.csv("Data/Lists/List of Birds/HBW_AVILIST_MCEPB_3473.csv")

BOTW_ENM_joined <- ranges_3473 %>% left_join(HBW_Avilist, by = "sci_name") 

dif1<- data.frame(scientific_name=setdiff(ranges_df$sci_name,AOI_concern$HBW.BirdLife.International..v9.1.))

