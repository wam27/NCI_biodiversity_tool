#______________________________
#___________ WDPA _____________
#______________________________

require(terra)
require(dplyr)

setwd("Z:/NCI_2026")

WDPA0 <- vect("Data/Protected_Areas/WDPA/WDPA_Mar2026_Public_shp_0/WDPA_Mar2026_Public_shp-polygons0.shp")
WDPA1 <- vect("Data/Protected_Areas/WDPA/WDPA_Mar2026_Public_shp_1/WDPA_Mar2026_Public_shp-polygons1.shp")
WDPA2 <- vect("Data/Protected_Areas/WDPA/WDPA_Mar2026_Public_shp_2/WDPA_Mar2026_Public_shp-polygons2.shp")

WDPA_ALL <- rbind(WDPA0,
                  WDPA1,
                  WDPA2)

WDPA_MCEPB <- WDPA_ALL[WDPA_ALL$ISO3 %in% c("MCO", "COL", "ECU", "PER", "BOL"),]


# ____ Saving Raw________________
writeVector(WDPA_MCEPB, 
            "Data/Protected_Areas/WDPA/WDPA_MCEPB.gpkg", 
            overwrite=TRUE)  
#______________________________


WDPA_MCEPB_clean <- vect("Data/Protected_Areas/WDPA/WDPA_MCEPB.gpkg")

WDPA_MCEPB_clean$area_code <- paste0("WDPA_", formatC(seq_len(nrow(WDPA_MCEPB_clean)), width=4, flag="0"))

iso_lookup <- c(COL = "Colombia", 
                ECU = "Ecuador", 
                PER = "Peru",
                BOL = "Bolivia",  
                MEX = "Mexico")

add_area <- function(sv, crs = "EPSG:6933") {
  areas <- expanse(project(sv, crs), unit = "m")
  sv$area_sqkm <- round(areas / 1e6, 4)
  sv$area_ha   <- round(areas / 1e4, 2)
  sv
}

normalize_names <- function(x) {
  stringi::stri_trans_general(x, "Latin-ASCII") |> trimws()
}


WDPA_MCEPB_clean$pais <- iso_lookup[WDPA_MCEPB_clean$ISO3] #full country name
WDPA_MCEPB_clean  <- add_area(WDPA_MCEPB_clean)            #add area
WDPA_MCEPB_clean$norm_name <- normalize_names(WDPA_MCEPB_clean$NAME) #norm names
names(WDPA_MCEPB_clean) <- tolower(names(WDPA_MCEPB_clean)) #lower case column names


# ____ Saving Clean________________
writeVector(WDPA_MCEPB_clean, 
            "Data/Protected_Areas/WDPA/WDPA_MCEPB_clean.gpkg", 
            overwrite=TRUE)  
#______________________________


#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


#______________________________
#___________ MCEPB _____________
#______________________________

MCEPB <- vect("Data/CountryBoundaries/MCEPB.gpkg")                                    # Area of Interest (any polygon where richness needs to be estimated)                                    
MCEPB$area_code <- paste0("CTR_", formatC(seq_len(nrow(MCEPB)), width=4, flag="0"))

MCEPB$norm_name <- normalize_names(MCEPB$COUNTRY) #norm names
names(MCEPB) <- tolower(names(MCEPB)) #lower case column names


normalize_pais <- function(x) {
  dplyr::case_when(
    # Colombia
    x %in% c("Colombia", "COLOMBIA", "Col", "COL") ~ "Colombia",
    # Ecuador
    x %in% c("Ecuador", "ECUADOR", "Ecu", "ECU") ~ "Ecuador",
    # Peru
    x %in% c("Peru", "Perú", "PERU", "PERÚ", "PER") ~ "Peru",
    # Bolivia
    x %in% c("Bolivia", "BOLIVIA", "BOL") ~ "Bolivia",
    # Mexico
    x %in% c("Mexico", "México", "MEXICO", "MÉXICO", "MEX") ~ "Mexico",
    # fallback — keeps value but flags it so you know to add a rule
    TRUE ~ x
  )
}

MCEPB$pais <- normalize_pais(MCEPB$pais)

# ____ Saving Clean________________
writeVector(MCEPB, 
            "Data/CountryBoundaries/MCEPB_clean.gpkg", 
            overwrite=TRUE)  
#______________________________

#______________________________
#___________ NCI CA ___________
#______________________________

NCI_PA <- vect("Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp")
NCI_PA$País <- normalize_pais(NCI_PA$País)
names(NCI_PA) <- normalize_names(names(NCI_PA)) #norm names
names(NCI_PA) <- tolower(names(NCI_PA)) #lower case column names
NCI_PA$area_code <- paste0("PA_", formatC(seq_len(nrow(NCI_PA)), width=4, flag="0"))
NCI_PA_clean  <- add_area(NCI_PA)
NCI_PA_clean$norm_name <- normalize_names(NCI_PA_clean$nombre_1) #norm names



# ____ Saving Clean________________
writeVector(NCI_PA_clean, 
            "Data/Protected_Areas/NCI_CA/202510_NCI_UdC_clean.gpkg", 
            overwrite=TRUE)  
#______________________________


#______________________________
#___________ Potenciales ______
#______________________________


POT <- vect("Data/Protected_Areas/Potenciales/Potenciales_2026_2030.shp")
POT$area_code <- paste0("POT_", formatC(seq_len(nrow(POT)), width=4, flag="0"))
POT$pais <- normalize_pais(POT$pais)
names(POT) <- normalize_names(names(POT)) #norm names
names(POT) <- tolower(names(POT)) #lower case column names
POT$norm_name <- normalize_names(POT$nombre) #norm names

# ____ Saving Clean________________
writeVector(POT, 
            "Data/Protected_Areas/Potenciales/Potenciales_2026_2030_clean.gpkg", 
            overwrite=TRUE)  

#______________________________

#______________________________
#___________ Programs ______
#______________________________

PRO <- vect("Data/Protected_Areas/Programas/Programas.gpkg")
PRO$area_code <- paste0("PRO_", formatC(seq_len(nrow(PRO)), width=4, flag="0"))
PRO$pais <- normalize_pais(PRO$pais)
names(PRO) <- normalize_names(names(PRO)) #norm names
names(PRO) <- tolower(names(PRO)) #lower case column names
PRO$norm_name <- normalize_names(PRO$nombre) #norm names

# ____ Saving Clean________________
writeVector(PRO, 
            "Data/Protected_Areas/Programas/Programas_clean.gpkg", 
            overwrite=TRUE)  

#______________________________

#______________________________
#___________ KBA ______
#______________________________


KBA <- vect("Data/Protected_Areas/KBAsGlobal_2025_September_02/KBAsMCEPB_2025.shp")
KBA$area_code <- paste0("KBA_", formatC(seq_len(nrow(KBA)), width=4, flag="0"))
KBA$Country <- normalize_pais(KBA$pais)
names(KBA) <- normalize_names(names(KBA)) #norm names
names(KBA) <- tolower(names(KBA)) #lower case column names
KBA$norm_name <- normalize_names(KBA$natname) #norm names

# ____ Saving Clean________________
writeVector(KBA, 
            "Data/Protected_Areas/KBAsGlobal_2025_September_02/KBAsMCEPB_2025_clean.gpkg", 
            overwrite=TRUE)  

#______________________________
