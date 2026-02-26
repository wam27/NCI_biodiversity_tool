#-------------------------
# LOAD PACKAGES
#-------------------------
library(auk)
library(dplyr)
library(terra)
library(stringr)

#-------------------------
# SET WORKING DIRECTORY
#-------------------------
setwd("D:/Projects2026/NCI_2026/")


#-------------------------
# READ FILTERED DATA INTO R
#-------------------------
ebd_data_col <- read_ebd("Data/Occurrences/eBird/mecpb_occ/ebd_Colombia_complete.txt")
ebd_data_ecu <- read_ebd("Data/Occurrences/eBird/mecpb_occ/ebd_Ecuador_complete.txt")
ebd_data_per<- read_ebd("Data/Occurrences/eBird/mecpb_occ/ebd_Peru_complete.txt")
ebd_data_bol<- read_ebd("Data/Occurrences/eBird/mecpb_occ/ebd_Bolivia_complete.txt")
ebd_data_mex<- read_ebd("Data/Occurrences/eBird/mecpb_occ/ebd_Mexico_complete.txt")

ebd_data_MCEPB <- rbind(ebd_data_col,
                        ebd_data_ecu,
                        ebd_data_per,
                        ebd_data_bol,
                        ebd_data_mex)

ebd_data_MCEPB_ac <- ebd_data_MCEPB %>%         
  filter(approved == "TRUE") %>%  
  filter(!str_detect(scientific_name, regex("undescribed", ignore_case = TRUE)))

write.csv(ebd_data_MCEPB_ac, "Data/Occurrences/eBird/eBird_AOI/ebd_ac_MCEPB_3428.csv", fileEncoding = "latin1")





#Colombia
ebd_col_appr_uniq <- ebd_data_col %>%         
  filter(approved == "TRUE") %>%  
  filter(!str_detect(scientific_name, regex("undescribed", ignore_case = TRUE))) %>%
  distinct(scientific_name)


ebird_col <- read.csv("Data/Lists/List of Birds/eBird/Lista_Aves_eBird_Col.csv", fileEncoding = "latin1")

dif1 <- data.frame(scientific_name=setdiff(ebd_col_appr_uniq$scientific_name,ebird_col$sci_name)) #to be removed from occurrences
dif2 <- data.frame(scientific_name=setdiff(ebird_col$sci_name,ebd_col_appr_uniq$scientific_name)) #to be added to occurrences

ebd_col_appr_uniq_nexo <- ebd_col_appr_uniq %>%
  anti_join(dif1, by= "scientific_name") %>%
  rbind(dif2)                                                                                     #1955 spp

#Ecuador
ebd_ecu_appr_uniq <- ebd_data_ecu %>%         
  filter(approved == "TRUE") %>%  
  filter(!str_detect(scientific_name, regex("undescribed", ignore_case = TRUE))) %>%
  distinct(scientific_name)

ebird_ecu <- read.csv("Data/Lists/List of Birds/eBird/Lista_Aves_eBird_ecu.csv", fileEncoding = "latin1")

dif3 <- data.frame(scientific_name=setdiff(ebd_data_ecu$scientific_name,ebird_ecu$sci_name)) #to be removed from occurrences
dif4 <- data.frame(scientific_name=setdiff(ebird_ecu$sci_name,ebd_data_ecu$scientific_name)) #to be added to occurrences

ebd_ecu_appr_uniq_nexo <- ebd_ecu_appr_uniq %>%
  anti_join(dif3, by= "scientific_name") %>%
  rbind(dif4)                                                                                     #1708 spp


#Peru
ebd_per_appr_uniq <- ebd_data_per %>%         
  filter(approved == "TRUE") %>%  
  filter(!str_detect(scientific_name, regex("undescribed", ignore_case = TRUE))) %>%
  distinct(scientific_name)

#Bolivia
ebd_bol_appr_uniq <- ebd_data_bol %>%         
  filter(approved == "TRUE") %>%  
  filter(!str_detect(scientific_name, regex("undescribed", ignore_case = TRUE))) %>%
  distinct(scientific_name)


#Mexico
ebd_mex_appr_uniq <- ebd_data_mex %>%         
  filter(approved == "TRUE") %>%  
  filter(!str_detect(scientific_name, regex("undescribed", ignore_case = TRUE))) %>%
  distinct(scientific_name)



ebd_MCEPB_appr <- rbind(ebd_col_appr_uniq,
                        ebd_ecu_appr_uniq,
                        ebd_per_appr_uniq,
                        ebd_bol_appr_uniq,
                        ebd_mex_appr_uniq)

ebd_MCEPB_appr_uniq <- ebd_MCEPB_appr %>%         
  distinct(sci_name=scientific_name)


ebd_data_MCEPB_appr_uniq <- ebd_data_MCEPB_appr%>%
  distinct(sci_name=scientific_name) %>%
  filter(!str_detect(sci_name, regex("undescribed", ignore_case = TRUE)))

length(unique(ebd_data_MCEPB_appr_uniq$sci_name))
#__________________________________________________________________________
#eBird data from Avibase
ebd_ab_col <- read.csv("Data/Lists/List of Birds/eBird/eBird_Colombia.csv", fileEncoding = "latin1")
ebd_ab_ecu <- read.csv("Data/Lists/List of Birds/eBird/eBird_Ecuador.csv", fileEncoding = "latin1")
ebd_ab_per<- read.csv("Data/Lists/List of Birds/eBird/eBird_Peru.csv", fileEncoding = "latin1")
ebd_ab_bol<- read.csv("Data/Lists/List of Birds/eBird/eBird_Bolivia.csv", fileEncoding = "latin1")
ebd_ab_mex<- read.csv("Data/Lists/List of Birds/eBird/eBird_Mexico.csv", fileEncoding = "latin1")


ebd_ab_MCEPB <- rbind(ebd_ab_col,
                      ebd_ab_ecu,
                      ebd_ab_per,
                      ebd_ab_bol,
                      ebd_ab_mex)

length(unique(ebd_ab_MCEPB$sci_name))


ebd_ab_MCEPB_uniq <- ebd_ab_MCEPB%>%
  distinct(sci_name, .keep_all=TRUE) 


##Merge data

ebd_ab_occ <- ebd_data_MCEPB_appr_uniq%>%
  left_join(ebd_ab_MCEPB_uniq, by="sci_name")

endemic_ebd <- ebd_ab_occ %>%
  filter(str_detect(observations, regex("endémico", ignore_case = TRUE)))



#Analysis

ebd_MCEPB_appr_unique <- ebd_data_MCEPB_appr%>%
  distinct(Scientific_name=scientific_name)

#Harmonized species list from five countries
HBW_AVI_ALL <- read.csv("Data/Lists/List of Birds/HBW_AVILIST_MCEPB_3473.csv")

ebd_HBW_AVI_ALL <- ebd_MCEPB_appr_unique %>%
  left_join(HBW_AVI_ALL, by="Scientific_name") 



#Country
ebd_data_appr <- ebd_data_col %>%         
  filter(approved == "TRUE")

#Transform to spatial
ebd_vect <- vect(ebd_data_appr, geom = c("longitude", "latitude"),
                 crs  = "EPSG:4326")


#Area of interest
AOI1 <- vect("Data/CountryBoundaries/MCEPB.gpkg")
AOI2 <- vect("Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp")
AOI3 <- vect("Data/Protected_Areas/Programas/Mosaicos/Mosaicos.shp")
AOI4 <- vect("Data/Protected_Areas/Programas/Supermosaicos/Supermosaicos.shp")

#Intersect poinst with area of interest
ebd_aoi  <- ebd_vect[AOI4]
ebd_aoi_df <- as.data.frame(ebd_aoi, geom = "XY") 

write.csv(ebd_aoi_df, "Data/Occurrences/eBird/eBird_AOI/Supermosaic_PER_1240.csv")
  

#_______________________
#Load filtered data
#NCI
ebd_aoi_col<- read.csv("Data/Occurrences/eBird/eBird_AOI/NCI_COL_1098.csv", fileEncoding = "latin1")
ebd_aoi_ecu<- read.csv("Data/Occurrences/eBird/eBird_AOI/NCI_ECU_1430.csv", fileEncoding = "latin1")
ebd_aoi_per<- read.csv("Data/Occurrences/eBird/eBird_AOI/NCI_PER_1323.csv", fileEncoding = "latin1")
ebd_aoi_bol<- read.csv("Data/Occurrences/eBird/eBird_AOI/NCI_BOL_388.csv", fileEncoding = "latin1")
ebd_aoi_mex<- read.csv("Data/Occurrences/eBird/eBird_AOI/NCI_MEX_304.csv", fileEncoding = "latin1")

ebd_aoi_mcepb <- rbind(ebd_aoi_col,
                       ebd_aoi_ecu,
                       ebd_aoi_per,
                       ebd_aoi_bol,
                       ebd_aoi_mex)

length(unique(ebd_aoi_mcepb$scientific_name))

#Transform to spatial
ebd_aoi_mcepb_vect <- vect(ebd_aoi_mcepb, geom = c("x", "y"),
                 crs  = "EPSG:4326")


#Mosaics
ebd_aoi_ecu<- read.csv("Data/Occurrences/eBird/eBird_AOI/Mosaic_ECU_1262.csv", fileEncoding = "latin1")
ebd_aoi_per<- read.csv("Data/Occurrences/eBird/eBird_AOI/Mosaic_PER_1345.csv", fileEncoding = "latin1")
ebd_aoi_mex<- read.csv("Data/Occurrences/eBird/eBird_AOI/Mosaic_MEX_450.csv", fileEncoding = "latin1")

ebd_aoi_epm <- rbind(ebd_aoi_ecu,
                       ebd_aoi_per,
                       ebd_aoi_mex
)

length(unique(ebd_aoi_epm$scientific_name))

#Transform to spatial
ebd_aoi_epm_vect <- vect(ebd_aoi_epm, geom = c("x", "y"),
                           crs  = "EPSG:4326")

#Supermosaics
ebd_aoi_col<- read.csv("Data/Occurrences/eBird/eBird_AOI/Supermosaic_COL_142.csv", fileEncoding = "latin1")
ebd_aoi_ecu<- read.csv("Data/Occurrences/eBird/eBird_AOI/Supermosaic_ECU_1321.csv", fileEncoding = "latin1")
ebd_aoi_per<- read.csv("Data/Occurrences/eBird/eBird_AOI/Supermosaic_PER_1240.csv", fileEncoding = "latin1")

ebd_aoi_cep <- rbind(ebd_aoi_col,
                     ebd_aoi_ecu,
                     ebd_aoi_per
)

#Transform to spatial
ebd_aoi_cep_vect <- vect(ebd_aoi_cep, geom = c("x", "y"),
                         crs  = "EPSG:4326")


# Load R function that computes species–PA relationships
path_function <- "Scripts/Git/NCI_biodiversity_tool/base/complete_scripts/"
ranges_pa <- dget(file.path(path_function, "Ranges_in_PA_fun.R"))

spp_name<- ebd_aoi_cep_vect$scientific_name

# Running function
r_pa <- ranges_pa(ebd_aoi_cep_vect, spp_name, AOI4)

# Extract outputs
n_spp     <- r_pa[[1]]                                                              # Total species richness across all CAs
spp_in_aoi <- r_pa[[2]]                                                             # Species-by-CA table with richness
ranges_in_aoi <- r_pa[[3]]                                                          # points overlapping AOI  

write.csv(spp_in_aoi, "Data/Occurrences/eBird/eBird_AOI/Supermosaic_CEP_1455.csv", fileEncoding = "latin1")
writeVector(ranges_in_aoi, "Data/Occurrences/eBird/eBird_AOI/Supermosaic_CEP_1455.gpkg",overwrite = TRUE)
