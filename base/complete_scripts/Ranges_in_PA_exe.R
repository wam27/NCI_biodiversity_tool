library(terra) 

# Set up the environment
setwd("D:/Projects2026/NCI_2026/")

path_function <- "Scripts/base/complete/"
ranges_pa <- dget(paste0(path_function,"Ranges_in_PA_fun.R"))


#Conservation areas
NCI <- vect("Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp") #Area de Conservación
ranges <- vect("Data/Ranges/REPTILES_GARD1.7/GARD_spatial_ALL.gpkg")
spp_name<- ranges$sciname

r_pa<-ranges_pa(ranges, spp_name, NCI)

n_spp <- r_pa[[1]]
spp_in_ca <- r_pa[[2]]
