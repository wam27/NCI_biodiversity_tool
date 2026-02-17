#-------------------------
# LOAD PACKAGES
#-------------------------
library(auk)
library(dplyr)

#-------------------------
# SET WORKING DIRECTORY
#-------------------------
setwd("D:/Projects2026/NCI_2026/")

#-------------------------
# PATH TO FULL EBD FILE
#-------------------------
ebd_file <- "Data/Occurrences/eBird/ebd_relOct-2025/ebd_relOct-2025.txt"

#-------------------------
# DEFINE COUNTRIES
#-------------------------
countries <- c("Mexico",
               "Colombia",
               "Ecuador",
               "Peru",
               "Bolivia")

#-------------------------
# CREATE AUK OBJECT
#-------------------------
ebd <- auk_ebd(ebd_file)

#-------------------------
# APPLY COUNTRY + COMPLETE FILTER
for (ctry in countries) {
  
  ebd_ctry <- auk_ebd(ebd_file) |>
    auk_country(ctry) |>
    auk_complete()
  
  auk_filter(
    ebd_ctry,
    file = paste0("Data/Occurrences/eBird/mecpb_occ/ebd_", ctry, ".txt"),
    overwrite = TRUE
  )
}

#-------------------------
# READ FILTERED DATA INTO R
#-------------------------
ebd_data <- read_ebd("Data/Occurrences/eBird/mecpb_occ/ebd_Colombia_complete.txt")
ebd_data_ecu <- read_ebd("Data/Occurrences/eBird/mecpb_occ/ebd_Ecuador_complete.txt")
ebd_data_per<- read_ebd("Data/Occurrences/eBird/mecpb_occ/ebd_Peru_complete.txt")
ebd_data_bol<- read_ebd("Data/Occurrences/eBird/mecpb_occ/ebd_Bolivia_complete.txt")
ebd_data_mex<- read_ebd("Data/Occurrences/eBird/mecpb_occ/ebd_Mexico_complete.txt")



#-------------------------
# REPORT BASIC INFO
#-------------------------
cat("Total records:", nrow(ebd_data), "\n")
cat("Total species:", length(unique(ebd_data$scientific_name)), "\n")
cat("Countries included:", unique(ebd_data$country), "\n")


#__________________________________________________________________________

#Analysis

#Colombia
ebd_data_approved <- ebd_data %>%         
  filter(approved == "TRUE")

#Ecuador
ebd_data_approved_ecu <- ebd_data_ecu %>%
  filter(approved == "TRUE")

#Peru
ebd_data_approved_per <- ebd_data_per %>%
  filter(approved == "TRUE")

#Bolivia
ebd_data_approved_bol <- ebd_data_bol %>%
  filter(approved == "TRUE")

#Mexico
ebd_data_approved_mex <- ebd_data_mex%>%
  filter(approved == "TRUE")

# Load R function that computes species–PA relationships
path_function <- "Scripts/Git/NCI_biodiversity_tool/base/complete_scripts/"
ranges_pa <- dget(file.path(path_function, "Ranges_in_PA_fun.R"))

AOI2 <- vect("Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp")

ebd_vect <- vect(ebd_data, geom = c("longitude", "latitude"),
  crs  = "EPSG:4326")


spp_name<- ebd_data_approved$scientific_name

# Running function
r_pa <- ranges_pa(ebd_vect, spp_name, AOI2)  
