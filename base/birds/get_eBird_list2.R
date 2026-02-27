#-------------------------
# LOAD PACKAGES
#-------------------------
library(auk)
library(dplyr)
library(terra)
library(stringr)
library(data.table)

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
  left_join(ebd_data_col, by=c("sci_name"="scientific_name"))

spp_ecu <- species_2%>%
  left_join(ebd_data_ecu, by=c("sci_name"="scientific_name"))

spp_per <- species_3%>%
  left_join(ebd_data_per, by=c("sci_name"="scientific_name"))

spp_bol <- species_4%>%
  left_join(ebd_data_bol, by=c("sci_name"="scientific_name"))

spp_mex <- species_5%>%
  left_join(ebd_data_mex, by=c("sci_name"="scientific_name"))


spp_mcepb <- rbind(spp_col,
                   spp_ecu,
                   spp_per,
                   spp_bol,
                   spp_mex
                   )


missing_spp <- spp_mcepb %>%
  filter(is.na(category))%>%
  distinct(sci_name)

spp_mcepb_p <- spp_mcepb%>%
  anti_join(missing_spp, by='sci_name')


#Get missing birds

dget("Scripts/Git/NCI_biodiversity_tool/base/birds/get_eBird_from_list.R")

targets<-missing_spp$sci_name

report <- get_ebird_list(
  targets    = targets,
  ebd_file   = "Data/Occurrences/eBird/ebd_relOct-2025/ebd_relOct-2025.txt",
  output_dir = "Data/Occurrences/eBird/missing/",
  overwrite  = FALSE
)

folder <- "Data/Occurrences/eBird/missing/"

files <- list.files(folder, pattern = "\\.txt$", full.names = TRUE)

all_data <- rbindlist(
  lapply(files, fread),
  fill = TRUE
)

