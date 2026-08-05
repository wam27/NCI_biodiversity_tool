#..............................................................................
#..............................................................................

#########################  BIODIVERSITY TOOL  #################################

#..............................................................................
#..............................................................................

#This tool will show biodiversity indicators within protected areas in the 
#Tropical Andes. We will get info on species richness, biodiversity indicators, 
#and threats.

#GOAL
#Harmonize MDD ranges with UICN checklist to get red list categories.

#At the end I extract ecological data from IUCN rredlist package to perform AOH
#analyses.


library(terra)
library(dplyr)
library(rredlist)
library(tictoc)
library(stringr)

setwd("Z:/NCI_2026")

####
#### 1. LOAD DATA ####
####

#IUCN
Global_Ranges1 <- vect("Data/Ranges/MAMMALS_IUCN/MAMMALS_PART1.shp")
Global_Ranges2 <- vect("Data/Ranges/MAMMALS_IUCN/MAMMALS_PART2.shp")

Global_Ranges_Total <- rbind(Global_Ranges1,Global_Ranges2)

Global_Ranges_Total_df<- values(Global_Ranges_Total)

#MDD Ranges
MAMMALS_ranges<-vect("Data/Ranges/MAMMALS_MDD/MDD_ALL_spatial.gpkg")

MAMMALS_ranges_df<- values(MAMMALS_ranges)
MAMMALS_ranges_df<- MAMMALS_ranges_df%>%
  distinct(sciname)

MAMMALS_ranges_df$sciName<-MAMMALS_ranges_df$sciname


##MDD LIST

MDD_GLOBA1.2<-read.csv("Data/Ranges/MAMMALS_MDD/MDD_v1.2_all_6485species.csv", encoding = "utf-8") #6485 OLD
MDD_GLOBA1.2$sciName <- gsub("_", " ", MDD_GLOBA1.2$sciName)


MDD_GLOBAL2.3<-read.csv("Data/Lists/List of Mammals/MDD/MDD_v2.3_6836species.csv", encoding = "utf-8") #6836 NEWEST
MDD_GLOBAL2.3$sciName <- gsub("_", " ", MDD_GLOBAL2.3$sciName)


normalize_common <- function(x) {
  x %>%
    str_to_lower() %>%
    str_replace_all("[^a-z\\s]", " ") %>%
    str_squish()
}

MDD_GLOBA1.2 <- MDD_GLOBA1.2 %>%
  mutate(common_name_norm = normalize_common(mainCommonName))

MDD_GLOBAL2.3 <- MDD_GLOBAL2.3 %>%
  mutate(common_name_norm = normalize_common(mainCommonName))


MDD_GLOBAL_merged <- MDD_GLOBA1.2 %>%
  left_join(
    MDD_GLOBAL2.3 %>%
      select(common_name_norm,
             sciname2_3 = sciName,
             category2_3=iucnStatus),
    by = "common_name_norm"
  )



MAMMALS_in_CA_list_join <- left_join(MAMMALS_ranges_df,MDD_GLOBAL_merged  %>%
                                       select(sciName, category1_2 = iucnStatus,sciname2_3, family,category2_3),
                                     by = "sciName")

MAMMALS_in_CA_list_join2 <- MAMMALS_in_CA_list_join %>%
  mutate(category = coalesce(category2_3, category1_2))

MAMMALS_in_CA_list_join2 <- MAMMALS_in_CA_list_join2 %>%
  mutate(sci_name = coalesce(sciname2_3, sciName))

MAMMALS_in_CA_list1<- MAMMALS_in_CA_list_join2 %>% 
  filter(!is.na(category))  %>%
  select(sciName,sci_name, family, category)


not_in_list<- MAMMALS_in_CA_list_join2 %>% 
  filter(is.na(category))  %>%
  select(sciName, sci_name,family)


MAMMALS_in_CA_list_join3 <- not_in_list %>%
  left_join(
    MDD_GLOBAL2.3 %>%
      select(sciName,
             category=iucnStatus),
    by = "sciName"
  )

MAMMALS_in_CA_list2<- MAMMALS_in_CA_list_join3 %>% 
  filter(!is.na(category))  %>%
  select(sciName,sci_name, family, category)


not_in_list2<- MAMMALS_in_CA_list_join3 %>% 
  filter(is.na(category))  %>%
  select(sciName, sci_name,family)



# get the data
hmw <- read.csv('https://github.com/jhpoelen/hmw/raw/main/hmw.csv')

hmw2 <- hmw %>%
  mutate(
    sciName = name %>%
      str_replace_all('[“”"]', '') %>%           # remove quote types
      str_replace_all('[™©®]', '') %>%           # remove rare symbols
      str_replace_all('[^\\p{L} ]', ' ') %>%     # keep letters (Unicode) + spaces
      str_squish()                               # trim + normalize spaces
  )


MAMMALS_in_CA_list_join4 <- not_in_list2 %>%
  left_join(
    hmw2 %>%
      select(sciName, statusAndConservation),
    by = "sciName")


normalize_iucn_text <- function(x) {
  x %>%
    str_to_lower() %>%
    str_replace_all("[’‘]", "'") %>%
    str_replace_all("[“”]", "") %>%
    str_replace_all("red last", "red list") %>%
    str_replace_all("red lust", "red list") %>%
    str_replace_all("\\[ucn", "iucn") %>%
    str_replace_all("[^a-z\\s]", " ") %>%
    str_squish()
}

extract_iucn_category <- function(text) {
  
  if (is.na(text) || text == "" || text == "null") {
    return(NA_character_)
  }
  
  txt <- normalize_iucn_text(text)
  
  # 1️⃣ EXPLICIT IUCN CATEGORIES — ABSOLUTE PRIORITY
  categories <- c(
    "critically endangered" = "CR",
    "endangered"            = "EN",
    "vulnerable"            = "VU",
    "near threatened"       = "NT",
    "least concern"         = "LC",
    "data deficient"        = "DD",
    "extract"               = "EX"
  )
  
  for (k in names(categories)) {
    if (str_detect(txt, paste0("\\b", k, "\\b"))) {
      return(categories[[k]])
    }
  }
  
  # 2️⃣ NOT EVALUATED — ONLY IF NO CATEGORY WAS FOUND
  if (str_detect(
    txt,
    "\\bnot (yet )?(been )?(assessed|evaluated)\\b|
     \\bhas not (yet )?(been )?(assessed|evaluated)\\b|
     \\bnot assessed on the iucn red list\\b"
  )) {
    return("NE")
  }
  
  return(NA_character_)
}


MAMMALS_in_CA_list_join5 <- MAMMALS_in_CA_list_join4 %>%
  mutate(
    category = sapply(statusAndConservation, extract_iucn_category)
  )


#Assign values manually

#MAMMALS_in_CA_list_join5$category[MAMMALS_in_CA_list_join5$sciName == "Cebus yuracus"] <- "NT"
MAMMALS_in_CA_list_join5$category[MAMMALS_in_CA_list_join5$sciName == "Cryptotis evaristoi"] <- "NE"


#Approved_3
MAMMALS_in_CA_list3 <- MAMMALS_in_CA_list_join5 %>%
  select(-statusAndConservation)

MAMMALS_in_CA_list_final<-rbind(MAMMALS_in_CA_list1,
                                MAMMALS_in_CA_list2,
                                MAMMALS_in_CA_list3)
MAMMALS_in_CA_list_final$category <- str_extract(MAMMALS_in_CA_list_final$category, "^[A-Z]+")

#Elevation from IUCN rredlist R package

get_elevation <- dget("Scripts/Git/NCI_biodiversity_tool/base/get_elevation_iucn_v1.R")


# Inicializar todas las columnas nuevas primero
MAMMALS_in_CA_list_final$min_elev <- NA
MAMMALS_in_CA_list_final$max_elev <- NA
MAMMALS_in_CA_list_final$systems <- NA
MAMMALS_in_CA_list_final$category2 <- NA
MAMMALS_in_CA_list_final$population_trend <- NA

tic()
# Aplicar a todas las filas
for (i in 1:nrow(MAMMALS_in_CA_list_final)) {
  
  # Separar genus y species del nombre científico
  genus <- sub(" .*", "", MAMMALS_in_CA_list_final$sci_name[i])
  species <- sub(".* ", "", MAMMALS_in_CA_list_final$sci_name[i])
  
  tic(paste(i,MAMMALS_in_CA_list_final$sci_name[i]))
  
  if (i > 1) Sys.sleep(2)
  
  resultado <- get_elevation(genus, species)
  
  MAMMALS_in_CA_list_final$min_elev[i] <- resultado$min_elev
  MAMMALS_in_CA_list_final$max_elev[i] <- resultado$max_elev
  MAMMALS_in_CA_list_final$systems[i] <- resultado$systems
  MAMMALS_in_CA_list_final$category2[i] <- resultado$category
  MAMMALS_in_CA_list_final$population_trend[i] <- resultado$population_trend
  MAMMALS_in_CA_list_final$restricted <- resultado$restricted
  
  toc()
}
toc()


MAMMALS_in_CA_list_final1<- MAMMALS_in_CA_list_final %>% 
  filter(!is.na(category2))


not_in_list3<- MAMMALS_in_CA_list_final %>% 
  filter(is.na(category2))


tic()
# Aplicar a todas las filas
for (i in 1:nrow(not_in_list3)) {
  
  # Separar genus y species del nombre científico
  genus <- sub(" .*", "", not_in_list3$sciName[i])
  species <- sub(".* ", "", not_in_list3$sciName[i])
  
  tic(paste(i,not_in_list3$sciName[i]))
  
  if (i > 1) Sys.sleep(2)
  
  resultado <- get_elevation(genus, species)
  
  not_in_list3$min_elev[i] <- resultado$min_elev
  not_in_list3$max_elev[i] <- resultado$max_elev
  not_in_list3$systems[i] <- resultado$systems
  not_in_list3$category2[i] <- resultado$category
  not_in_list3$population_trend[i] <- resultado$population_trend
  not_in_list3$restricted <- resultado$restricted
  
  toc()
}
toc()

MAMMALS_in_CA_list_final1.1<- not_in_list3 %>% 
  filter(!is.na(category2))

not_in_list4<- not_in_list3 %>% 
  filter(is.na(category2))

MAMMALS_in_CA_list_altern<-rbind(MAMMALS_in_CA_list1,
                                 MAMMALS_in_CA_list2,
                                 MAMMALS_in_CA_list3)

not_in_list5<-left_join(not_in_list4, MAMMALS_in_CA_list_altern  %>%
                          select(sciName,altcat=category),
                        by = "sciName")


not_in_list5 <- not_in_list5 %>%
  mutate(
    sci_name_alt = str_extract(altcat, "(?<=\\bas\\s)[A-Z][a-z]+\\s[a-z]+")
  )


not_in_list6<- not_in_list5 %>% 
  filter(is.na(sci_name_alt))

MAMMALS_in_CA_list_final2<- not_in_list5 %>% 
  filter(!is.na(sci_name_alt))


tic()
# Aplicar a todas las filas
for (i in 1:nrow(MAMMALS_in_CA_list_final2)) {
  
  # Separar genus y species del nombre científico
  genus <- sub(" .*", "", MAMMALS_in_CA_list_final2$sci_name_alt[i])
  species <- sub(".* ", "", MAMMALS_in_CA_list_final2$sci_name_alt[i])
  
  tic(paste(i,MAMMALS_in_CA_list_final2$sci_name_alt[i]))
  
  if (i > 1) Sys.sleep(2)
  
  resultado <- get_elevation(genus, species)
  
  MAMMALS_in_CA_list_final2$min_elev[i] <- resultado$min_elev
  MAMMALS_in_CA_list_final2$max_elev[i] <- resultado$max_elev
  MAMMALS_in_CA_list_final2$systems[i] <- resultado$systems
  MAMMALS_in_CA_list_final2$category2[i] <- resultado$category
  MAMMALS_in_CA_list_final2$population_trend[i] <- resultado$population_trend
  MAMMALS_in_CA_list_final2$restricted <- resultado$restricted
  
  toc()
}
toc()


MAMMALS_in_CA_list_final3<-MAMMALS_in_CA_list_final2%>%
  select(-altcat,-sci_name_alt)


not_in_list6$population_trend <- "Unknown"

MAMMALS_in_CA_list_final4<-not_in_list6%>%
  select(-altcat,-sci_name_alt)



MAMMALS_in_CA_list_final5<- rbind(MAMMALS_in_CA_list_final1,
                                  MAMMALS_in_CA_list_final1.1,
                                  MAMMALS_in_CA_list_final3,
                                  MAMMALS_in_CA_list_final4)


MAMMALS_in_CA_list_final6 <- MAMMALS_in_CA_list_final5 %>%
  mutate(category3 = coalesce(category2, category))

MAMMALS_in_CA_list_final7<-MAMMALS_in_CA_list_final6%>%
  select(-category2,-category)%>%
  rename(category=category3)


MAMMALS_in_CA_list_final7 <- MAMMALS_in_CA_list_final7 |>
  mutate(across(where(is.list), ~ sapply(., function(x) paste(x, collapse = "; "))))

MAMMALS_in_CA_list_final8<-MAMMALS_in_CA_list_final7%>%
  rename(sciname=sciName)

write.csv(MAMMALS_in_CA_list_final8,"Data/Lists/List of Mammals/Mammals_MCEPB_1430.csv", fileEncoding = "latin1")




