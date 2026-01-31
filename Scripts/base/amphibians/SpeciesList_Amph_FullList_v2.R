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


Amph_ranges_all<- vect("Data/Ranges/AMPHIBIANS_IUCN/IUCN_spatial_ALL.gpkg")
Amph_ranges_all_df<- values(Amph_ranges_all)
Amph_ALL_df_unique<-Amph_ranges_all_df%>%
  distinct(sci_name)

info_df<-Amph_ALL_df_unique

#Get ecology data
get_elevation <- dget("Scripts/base/get_elevation_iucn_v1.R")


# Inicializar todas las columnas nuevas primero
info_df$min_elev <- NA
info_df$max_elev <- NA
info_df$systems <- NA
info_df$category <- NA
info_df$population_trend <- NA
info_df$habitats <- NA

tic()
# Aplicar a todas las filas
for (i in 1:nrow(info_df)) {
  
  # Separar genus y species del nombre científico
  genus <- sub(" .*", "", info_df$sci_name[i])
  species <- sub(".* ", "", info_df$sci_name[i])
  
  tic(paste(i,info_df$sci_name[i]))
  
  if (i > 1) Sys.sleep(2)
  
  resultado <- get_elevation(genus, species)
  
  info_df$min_elev[i] <- resultado$min_elev
  info_df$max_elev[i] <- resultado$max_elev
  info_df$systems[i] <- resultado$systems
  info_df$category[i] <- resultado$category
  info_df$population_trend[i] <- resultado$population_trend
  info_df$habitats[i] <- resultado$habitats
  
  toc()
}
toc()

Amph_ENR_ranges_NCI_df2<-info_df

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
write.csv(Amph_ENR_ranges_NCI_df2,"Data/Lists/List of Amphibians/Amphibians_MCEPB_2130.csv")
