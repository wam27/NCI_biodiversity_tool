#..............................................................................
#..............................................................................

#########################  BIODIVERSITY TOOL  #################################

#..............................................................................
#..............................................................................

#This tool will show biodiversity indicators within protected areas in the 
#Tropical Andes. We will get info on species richness, biodiversity indicators, 
#and threats.

#GOAL
#Harmonize GARD ranges with UICN checklist to get red list categories.

#At the end I extract ecological data from IUCN rredlist package to perform AOH
#analyses.


library(terra)
library(dplyr)
library(rredlist)
library(tictoc)
library(stringr)
library(stringdist)

setwd("D:/Projects2026/NCI_2026/")

####
#### 1. LOAD DATA ####
####

REPT_in_CA_ranges_ENR<-read.csv("Data/Lists/List of Reptiles/Reptiles_in_CA.csv", fileEncoding = "latin1")
REPT_in_CA_ranges_ENR_disct<-REPT_in_CA_ranges_ENR%>%
  distinct(binomial)

REPT_in_CA_ranges_ENR_disct<-REPT_in_CA_ranges_ENR_disct%>%
  rename(sci_name=binomial)

#All_species GARD
gard<- vect("Data/Ranges/REPTILES_GARD1.7/GARD_spatial_ALL.gpkg")
gard_df<-values(gard)
gard_df<-gard_df %>%
  rename(sci_name=binomial)


#Elevation from IUCN rredlist R package

get_elevation <- dget("Scripts/base/get_elevation_iucn_v1.R")


# Inicializar todas las columnas nuevas primero
REPT_in_CA_ranges_ENR_disct$min_elev <- NA
REPT_in_CA_ranges_ENR_disct$max_elev <- NA
REPT_in_CA_ranges_ENR_disct$systems <- NA
REPT_in_CA_ranges_ENR_disct$category <- NA
REPT_in_CA_ranges_ENR_disct$population_trend <- NA

tic()
# Aplicar a todas las filas
for (i in 1:nrow(REPT_in_CA_ranges_ENR_disct)) {
  
  # Separar genus y species del nombre científico
  genus <- sub(" .*", "", REPT_in_CA_ranges_ENR_disct$binomial[i])
  species <- sub(".* ", "", REPT_in_CA_ranges_ENR_disct$binomial[i])
  
  tic(paste(i,REPT_in_CA_ranges_ENR_disct$binomial[i]))
  
  if (i > 1) Sys.sleep(2)
  
  resultado <- get_elevation(genus, species)
  
  REPT_in_CA_ranges_ENR_disct$min_elev[i] <- resultado$min_elev
  REPT_in_CA_ranges_ENR_disct$max_elev[i] <- resultado$max_elev
  REPT_in_CA_ranges_ENR_disct$systems[i] <- resultado$systems
  REPT_in_CA_ranges_ENR_disct$category[i] <- resultado$category
  REPT_in_CA_ranges_ENR_disct$population_trend[i] <- resultado$population_trend
  REPT_in_CA_ranges_ENR_disct$restricted <- resultado$restricted
  
  toc()
}
toc()


syn_df<- read.csv("Data/Lists/List of Reptiles/reptile_synonyms_2023_04.csv", fileEncoding = "latin1")


normalize_name <- function(x) {
  x %>%
    str_to_lower() %>%
    str_replace_all("[^a-z\\s]", "") %>%
    str_squish()
}

REPT_in_CA_ranges_ENR_disct2 <- REPT_in_CA_ranges_ENR_disct %>%
  mutate(sci_name_norm = normalize_name(sci_name))

syn_df <- syn_df %>%
  mutate(
    synonym_norm = normalize_name(synonym),
    current_norm = normalize_name(current.name)
  )



find_best_synonym <- function(sci_name, syn_df) {
  
  candidates <- syn_df %>%
    filter(synonym_norm == sci_name)
  
  if (nrow(candidates) == 0) {
    return(NA_character_)
  }
  
  if (nrow(candidates) == 1) {
    return(candidates$current.name)
  }
  
  # Multiple candidates → choose closest accepted name
  distances <- stringdist(
    sci_name,
    candidates$current_norm,
    method = "jw"   # Jaro-Winkler works very well for taxonomic names
  )
  
  candidates$distance <- distances
  
  candidates %>%
    arrange(distance) %>%
    slice(1) %>%
    pull(current.name)
}

REPT_in_CA_ranges_ENR_disct2 <- REPT_in_CA_ranges_ENR_disct2 %>%
  rowwise() %>%
  mutate(
    current.name = find_best_synonym(sci_name_norm, syn_df)
  ) %>%
  ungroup()%>%
  select(-sci_name_norm)

In_list<-REPT_in_CA_ranges_ENR_disct2%>%
  filter(!is.na(category2))

not_in_list<-REPT_in_CA_ranges_ENR_disct2%>%
  filter(is.na(category2))

tic()
# Aplicar a todas las filas
for (i in 1:nrow(not_in_list)) {
  
  # Separar genus y species del nombre científico
  genus <- sub(" .*", "", not_in_list$current.name[i])
  species <- sub(".* ", "", not_in_list$current.name[i])
  
  tic(paste(i,not_in_list$current.name[i]))
  
  if (i > 1) Sys.sleep(2)
  
  resultado <- get_elevation(genus, species)
  
  not_in_list$min_elev[i] <- resultado$min_elev
  not_in_list$max_elev[i] <- resultado$max_elev
  not_in_list$systems[i] <- resultado$systems
  not_in_list$category2[i] <- resultado$category
  not_in_list$population_trend[i] <- resultado$population_trend
  not_in_list$restricted <- resultado$restricted
  
  toc()
}
toc()

In_list2<-not_in_list%>%
  filter(!is.na(category2))

not_in_list2<-not_in_list%>%
  filter(is.na(category2))


not_in_list2$category2<-"NE"
not_in_list2$population_trend<-"Unknown"


REPT_in_CA_ranges_ENR_disct3<-rbind(In_list,
                                    In_list2,
                                    not_in_list2)



REPT_in_CA_ranges_ENR_disct4 <- REPT_in_CA_ranges_ENR_disct3 %>%
  left_join(
    gard_df %>%
      select(sci_name, family),
    by = "sci_name"
  )


REPT_in_CA_ranges_ENR_disct4 <- REPT_in_CA_ranges_ENR_disct4 |>
  mutate(across(where(is.list), ~ sapply(., function(x) paste(x, collapse = "; "))))

write.csv(REPT_in_CA_ranges_ENR_disct4,"Data/Lists/List of Reptiles/Reptiles_in_CA_IUCN.csv", fileEncoding = "latin1")

