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
ebd_data2 <- read_ebd("Data/Occurrences/eBird/mecpb_occ/ebd_Colombia.txt")

#-------------------------
# REPORT BASIC INFO
#-------------------------
cat("Total records:", nrow(ebd_data), "\n")
cat("Total species:", length(unique(ebd_data$scientific_name)), "\n")
cat("Countries included:", unique(ebd_data$country), "\n")


#__________________________________________________________________________

#Analysis

ebd_data_approved <- ebd_data %>%
  filter(approved == "TRUE")


