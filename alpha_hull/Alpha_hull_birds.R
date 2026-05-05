library(pushoverr)
library(alphahull)
library(terra)
library(auk)
library(dplyr)
library(lubridate)
library(tictoc)


setwd("Z:/NCI_2026")
#set_pushover_user(user="u7f1fpykup14qxbxhfd4j5ox8qfojt")
#set_pushover_app(token="a6td7gih26btqz3bp1k9gd9btkyyj1")


#Load Functions
arc2line <- dget("Scripts/Git/NCI_biodiversity_tool/alpha_hull/arc2line.R")
ahull2lines <- dget("Scripts/Git/NCI_biodiversity_tool/alpha_hull/ahull2lines_v3.R")
spLines2poly <- dget("Scripts/Git/NCI_biodiversity_tool/alpha_hull/spLines2poly_v2.R")
alphahull <- dget("Scripts/Git/NCI_biodiversity_tool/alpha_hull/alphahull_v4.R")


##################SET VARIABLES################

buffer = 1000 #set in m

################################################

####Load Data
#Avilist_HBW <- read.csv("Data/Lists/List of Birds/HBW_AVILIST_NCI_CA_2242.csv")
#targets <- Avilist_HBW$Scientific_name
targets <- 'Lipaugus atter'
#targetsBL <- Avilist_HBW$Scientific_name_BL
#sp_code <- Avilist_HBW$Species_code_Cornell_Lab
#Get ranges in NCI conservation areas
HBW_ENR_NCI <- vect(paste0("Data/Ranges/BIRDS_HBW_Birdlife/species/Birds_ENR_NCI_CA.gpkg"))


#Load eBird records
f_ebd <- "Data/Occurrences/eBird/ebd_relOct-2025/ebd_relOct-2025.txt"
ebd <- auk_ebd(f_ebd)

# report.table <- report.table[,-1]
report.table <- data.frame(SciName = character(),
                           TotalPresences = double(),
                           Errors = character(),
                           Time = double(),
                           stringsAsFactors = FALSE)


tic()
for (i in 1331:length(targets)){
  has.error <- tryCatch({
    
    start.time <- Sys.time()
    
    sci.name <- as.character(targets[i])
    sci.name.BL <- as.character(targetsBL[i])
    tic(paste(i,sci.name))

    report.table[i,"SciName"] <- sci.name
    
    spp.bl <- HBW_ENR_NCI[HBW_ENR_NCI$sci_name == sci.name.BL, ]
    
    ebd_sp <- read.csv(paste0("Data/Occurrences/eBird/eBird_text2/", sp_code[i], "_ebird.txt"), sep = "\t")
    
    ebd_sp <- ebd_sp %>%
      filter(APPROVED == 1) %>%
      rename(
        decimalLatitude = LATITUDE,
        decimalLongitude = LONGITUDE
      )
    
    ebd_sp <- subset(ebd_sp, !(PROTOCOL.NAME == "Traveling" & 
                                 (DURATION.MINUTES > 180 | 
                                    EFFORT.DISTANCE.KM > 3)
                               ))
    
    ebd_sp <- ebd_sp[,colSums(is.na(ebd_sp))==0]
    
    ebd_sp <- ebd_sp %>%
      mutate(year = year(OBSERVATION.DATE)) %>%
      mutate(url = paste0("https://ebird.org/checklist/", SAMPLING.EVENT.IDENTIFIER)) %>%
      mutate(keep = ifelse((PROTOCOL.NAME == "Historical" | PROTOCOL.NAME == "Incidental"),"N","Y"))
    
    species <- subset(ebd_sp, keep=="Y")
    
    write.csv(species, paste0("Data/Occurrences/eBird/eBird_text2/filtered/", sp_code[i], "_ebird.txt"))

    alpha.hull <- alphahull(points = species, 
                        polygon = spp.bl, 
                        #alpha = alpha, 
                        buffer = buffer)


    alpha <- alpha.hull[[2]]

    alpha.hull <- alpha.hull[[1]]
    
    alpha.hull_vect <- vect(alpha.hull)
    
    writeVector(alpha.hull_vect, paste0("Scratch/AlphaHull2/",sp_code[i],"_hull_",round(alpha/1000),".gpkg"), overwrite=TRUE)

    end.time <- Sys.time()
    report.table[i,toc()] <- end.time - start.time
    
    }, error = function(e){
    conditionMessage(e)
  })
if(is.null(has.error)|has.error==0){
    next
  } else{
    report.table[i,"Errors"] <- has.error
    pushover(paste(sci.name,as.character(has.error)))
    has.error<-NULL
  }
}
toc()

