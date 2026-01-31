#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

#########################  BIODIVERSITY TOOL ALL RANGES ########################

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

#### READ ME ####

#This tool will show biodiversity indicators within protected areas in the 
#Tropical Andes. We will get info on species richness, biodiversity indicators, 
#and threats.

library(tidyverse) # For data manipulation
library(terra) 
library(rredlist)
library(tictoc)

# Set up the environment
setwd("D:/Projects2026/NCI_2026/")


Amph_ENR_ranges_NCI<- vect("Data/Ranges/AMPHIBIANS_IUCN/Amph_NCI_CA_ENR.gpkg")
Amph_ENR_ranges_NCI_df<- values(Amph_ENR_ranges_NCI)


#Get ecology data
get_elevation <- dget("Scripts/base/get_elevation_iucn_v1.R")


# Inicializar todas las columnas nuevas primero
Amph_ENR_ranges_NCI_df$min_elev <- NA
Amph_ENR_ranges_NCI_df$max_elev <- NA
Amph_ENR_ranges_NCI_df$systems <- NA
Amph_ENR_ranges_NCI_df$category <- NA
Amph_ENR_ranges_NCI_df$population_trend <- NA
Amph_ENR_ranges_NCI_df$restricted <- NA

tic()
# Aplicar a todas las filas
for (i in 1:nrow(Amph_ENR_ranges_NCI_df)) {
  
  # Separar genus y species del nombre científico
  genus <- sub(" .*", "", Amph_ENR_ranges_NCI_df$sci_name[i])
  species <- sub(".* ", "", Amph_ENR_ranges_NCI_df$sci_name[i])
  
  tic(paste(i,Amph_ENR_ranges_NCI_df$sci_name[i]))
  
  if (i > 1) Sys.sleep(2)
  
  resultado <- get_elevation(genus, species)
  
  Amph_ENR_ranges_NCI_df$min_elev[i] <- resultado$min_elev
  Amph_ENR_ranges_NCI_df$max_elev[i] <- resultado$max_elev
  Amph_ENR_ranges_NCI_df$systems[i] <- resultado$systems
  Amph_ENR_ranges_NCI_df$category[i] <- resultado$category
  Amph_ENR_ranges_NCI_df$population_trend[i] <- resultado$population_trend
  Amph_ENR_ranges_NCI_df$restricted <- resultado$restricted
  
  toc()
}
toc()
Amph_ENR_ranges_NCI_df2<-Amph_ENR_ranges_NCI_df

# Identify species w/ both elevations as NAs
rows_NA <- is.na(Amph_ENR_ranges_NCI_df2$min_elev) & Amph_ENR_ranges_NCI_df2$max_elev>=0

for (i in which(rows_NA)) {
  
  # Search matches
  matching <- Amph_ENR_ranges_NCI_df2[is.na(Amph_ENR_ranges_NCI_df2$min_elev) & Amph_ENR_ranges_NCI_df2$max_elev>=0,]
  
  if (nrow(matching) > 0) {
    Amph_ENR_ranges_NCI_df2$min_elev[i] <- 0
    cat("Replaced:",i, "\n")
  }
}

Amph_ENR_ranges_NCI_df2 <- Amph_ENR_ranges_NCI_df2 |>
  mutate(across(where(is.list), ~ sapply(., function(x) paste(x, collapse = "; "))))

#Save matching species
write.csv(Amph_ENR_ranges_NCI_df2,"Data/Lists/List of Amphibians/Amphibians_NCI_CA_808.csv")
